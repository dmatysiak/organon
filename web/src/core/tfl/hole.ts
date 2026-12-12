// TFL hole types and hole solver — ported from Organon.Tfl.Hole

import type { SrcPos } from "./document";
import {
  termExprEq,
  type Inference,
  type SignedTerm,
  type Statement,
  type Term,
  type TermExpr,
  type WildSign,
} from "./types";
import { validate } from "./validity";

/** The surface syntax a term hole was written in; a fill is rendered in it. */
export type HoleSyntax = "algebraic" | "english";

/** Where a term hole sits in the source: the position of its `?`. */
export type HoleSite = {
  readonly pos: SrcPos;
  readonly syntax: HoleSyntax;
};

export type ConcreteSTH = { readonly tag: "ConcreteSTH"; readonly st: SignedTerm };

/** The term of an open signed term: known, or an unknown atomic term (`?`). */
export type TermH =
  | { readonly tag: "KnownTerm"; readonly expr: TermExpr }
  | { readonly tag: "TermHole"; readonly site: HoleSite };

/** One subscript of an open signed term: known, or the `?` in `<1,?>`. */
export type PosH =
  | { readonly tag: "KnownPos"; readonly pos: number }
  | { readonly tag: "PosHole"; readonly at: SrcPos };

/** The subscripts of an open signed term. */
export type PositionsH =
  /** A list of fixed length, possibly empty: `<1,?>`. */
  | { readonly tag: "Positions"; readonly items: readonly PosH[] }
  /** An unknown, non-empty list of any length: `<?>`. */
  | { readonly tag: "AllPositionsHole"; readonly at: SrcPos };

/**
 * Sign known; the term or some subscripts unknown:
 * `+ ?`, `every ? is P`, `+ Love<1,?>`, `+ Girl<?>`, `+ ?<?>`.
 */
export type OpenSTH = {
  readonly tag: "OpenSTH";
  readonly sign: WildSign;
  readonly term: TermH;
  readonly positions: PositionsH;
};

export type SignedTermH =
  | ConcreteSTH
  | OpenSTH
  /** Sign and term both unknown: a bare `?`. */
  | { readonly tag: "HoleSTH" };

export type StatementH =
  | { readonly tag: "StmtH"; readonly terms: readonly SignedTermH[] }
  | { readonly tag: "WholeStmtH" };

export type InferenceH = {
  readonly premises: readonly StatementH[];
  readonly conclusion: StatementH;
};

/** The value found for one hole. */
export type Filling =
  | { readonly tag: "TermFilling"; readonly site: HoleSite; readonly term: Term }
  /**
   * The subscripts that replace one `?` inside `<…>`: a single index for
   * a PosHole, the whole list for an AllPositionsHole.
   */
  | {
      readonly tag: "PositionFilling";
      readonly at: SrcPos;
      readonly positions: readonly number[];
    };

/** One way to fill every term and subscript hole so the inference validates. */
export type HoleSolution = {
  /** The value chosen for each hole, in source order. */
  readonly fillings: readonly Filling[];
  readonly inference: Inference;
};

/** Upper bound on the number of assignments solveHoles will try. */
const MAX_ASSIGNMENTS = 10000;

type Candidate = { readonly st: SignedTerm; readonly fillings: Filling[] };

function samePositions(a: readonly number[], b: readonly number[]): boolean {
  return a.length === b.length && a.every((p, i) => p === b[i]);
}

function termFits(t: TermH, te: TermExpr): boolean {
  return t.tag === "KnownTerm" ? termExprEq(t.expr, te) : te.tag === "Atomic";
}

function positionsFit(ps: PositionsH, actual: readonly number[]): boolean {
  if (ps.tag === "AllPositionsHole") return actual.length > 0;
  return (
    ps.items.length === actual.length &&
    ps.items.every((ph, i) => ph.tag === "PosHole" || ph.pos === actual[i])
  );
}

function fillingsFor(
  open: OpenSTH,
  te: TermExpr,
  actual: readonly number[],
): Filling[] {
  const out: Filling[] = [];
  if (open.term.tag === "TermHole" && te.tag === "Atomic") {
    out.push({ tag: "TermFilling", site: open.term.site, term: te.term });
  }
  if (open.positions.tag === "AllPositionsHole") {
    out.push({ tag: "PositionFilling", at: open.positions.at, positions: actual });
  } else {
    open.positions.items.forEach((ph, i) => {
      if (ph.tag === "PosHole") {
        out.push({ tag: "PositionFilling", at: ph.at, positions: [actual[i]] });
      }
    });
  }
  return out;
}

/**
 * Solve the term and subscript holes of an inference.
 *
 * An open signed term ranges over the (term, subscripts) pairs that occur
 * concretely in the inference and agree with its known parts. A term hole
 * takes atomic terms only. Every assignment is validated and the valid
 * ones are returned.
 *
 * Returns null when the inference has no open signed term, has a hole of
 * another kind, or has more than MAX_ASSIGNMENTS candidate assignments.
 */
export function solveHoles(inf: InferenceH): HoleSolution[] | null {
  const rows: (ConcreteSTH | OpenSTH)[][] = [];
  for (const sh of [...inf.premises, inf.conclusion]) {
    if (sh.tag === "WholeStmtH") return null;
    const row: (ConcreteSTH | OpenSTH)[] = [];
    for (const sth of sh.terms) {
      if (sth.tag === "HoleSTH") return null;
      row.push(sth);
    }
    rows.push(row);
  }
  const slots = rows.flat();

  // Distinct (term, subscripts) pairs that occur concretely.
  const occurrences: SignedTerm[] = [];
  for (const sth of slots) {
    if (sth.tag !== "ConcreteSTH") continue;
    const st = sth.st;
    const seen = occurrences.some(
      (o) => termExprEq(o.termExpr, st.termExpr) && samePositions(o.positions, st.positions),
    );
    if (!seen) occurrences.push(st);
  }

  const candidates = (open: OpenSTH): Candidate[] =>
    occurrences
      .filter((o) => termFits(open.term, o.termExpr) && positionsFit(open.positions, o.positions))
      .map((o) => ({
        st: { sign: open.sign, termExpr: o.termExpr, positions: o.positions },
        fillings: fillingsFor(open, o.termExpr, o.positions),
      }));

  const opens = slots.filter((sth): sth is OpenSTH => sth.tag === "OpenSTH");
  if (opens.length === 0) return null;
  const choices = opens.map(candidates);
  let total = 1;
  for (const c of choices) {
    total *= c.length;
    if (total > MAX_ASSIGNMENTS) return null;
  }
  if (total === 0) return [];

  const solutions: HoleSolution[] = [];
  // Odometer over the choices; the last open term varies fastest.
  const idx: number[] = new Array(opens.length).fill(0);
  for (;;) {
    let k = 0;
    const fillings: Filling[] = [];
    const stmts: Statement[] = rows.map((row) => ({
      terms: row.map((sth): SignedTerm => {
        if (sth.tag === "ConcreteSTH") return sth.st;
        const c = choices[k][idx[k]];
        k++;
        fillings.push(...c.fillings);
        return c.st;
      }),
    }));
    const inference: Inference = {
      premises: stmts.slice(0, -1),
      conclusion: stmts[stmts.length - 1],
    };
    if (validate(inference).tag === "Valid") solutions.push({ fillings, inference });

    let i = opens.length - 1;
    while (i >= 0 && ++idx[i] === choices[i].length) {
      idx[i] = 0;
      i--;
    }
    if (i < 0) break;
  }
  return solutions;
}
