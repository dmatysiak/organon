// TFL Parser — ported from Organon.Tfl.Parser
// Hand-rolled recursive descent (replaces megaparsec).

import type {
  HoleSite,
  PosH,
  PositionsH,
  SignedTermH,
  StatementH,
  TermH,
  InferenceH,
} from "./hole";
import {
  Sign,
  Wild,
  Fixed,
  Atomic,
  Compound,
  TermName,
  TermComp,
  type WildSign,
  type Term,
  type TermExpr,
  type SignedTerm,
  type Statement,
  type Inference,
} from "./types";

// ---------------------------------------------------------------------------
// Parse error
// ---------------------------------------------------------------------------

export class ParseError {
  constructor(
    public readonly line: number,
    public readonly col: number,
    public readonly message: string,
  ) {}
}

// ---------------------------------------------------------------------------
// Parser state
// ---------------------------------------------------------------------------

export class ParserState {
  pos = 0;
  line = 1;
  col = 1;

  constructor(public readonly input: string) {}

  get eof(): boolean {
    return this.pos >= this.input.length;
  }

  peek(): string {
    return this.input[this.pos] ?? "";
  }

  advance(): string {
    const ch = this.input[this.pos++];
    if (ch === "\n") {
      this.line++;
      this.col = 1;
    } else {
      this.col++;
    }
    return ch;
  }

  save(): { pos: number; line: number; col: number } {
    return { pos: this.pos, line: this.line, col: this.col };
  }

  restore(s: { pos: number; line: number; col: number }): void {
    this.pos = s.pos;
    this.line = s.line;
    this.col = s.col;
  }

  error(msg: string): ParseError {
    return new ParseError(this.line, this.col, msg);
  }

  /** Horizontal whitespace + line comments (no newlines). */
  sc(): void {
    while (!this.eof) {
      const ch = this.peek();
      if (ch === " " || ch === "\t") {
        this.advance();
      } else if (
        ch === "-" &&
        this.pos + 1 < this.input.length &&
        this.input[this.pos + 1] === "-"
      ) {
        while (!this.eof && this.peek() !== "\n") this.advance();
      } else {
        break;
      }
    }
  }

  /** Whitespace including newlines + line comments. */
  scn(): void {
    while (!this.eof) {
      const ch = this.peek();
      if (ch === " " || ch === "\t" || ch === "\n" || ch === "\r") {
        this.advance();
      } else if (
        ch === "-" &&
        this.pos + 1 < this.input.length &&
        this.input[this.pos + 1] === "-"
      ) {
        while (!this.eof && this.peek() !== "\n") this.advance();
      } else {
        break;
      }
    }
  }

  /**
   * Case-insensitive keyword match followed by horizontal whitespace.
   * Returns true if matched, false otherwise (restores position).
   */
  symbol(kw: string): boolean {
    const s = this.save();
    for (let i = 0; i < kw.length; i++) {
      if (this.eof || this.peek().toLowerCase() !== kw[i].toLowerCase()) {
        this.restore(s);
        return false;
      }
      this.advance();
    }
    // Keyword must not be followed by a term char (prevents "every" matching "everyX")
    // Exception: "∴" and "non-" are always valid even when followed by a term char
    if (
      !this.eof &&
      isTflTermChar(this.peek()) &&
      kw !== "∴" &&
      kw !== "non-"
    ) {
      this.restore(s);
      return false;
    }
    this.sc();
    return true;
  }

  /** Take characters while predicate holds (at least 1). Returns null on failure. */
  takeWhile1(pred: (c: string) => boolean): string | null {
    let result = "";
    while (!this.eof && pred(this.peek())) {
      result += this.advance();
    }
    return result.length === 0 ? null : result;
  }

  /** Consume horizontal whitespace only (no newlines). */
  hspace(): void {
    while (!this.eof) {
      const ch = this.peek();
      if (ch === " " || ch === "\t") {
        this.advance();
      } else {
        break;
      }
    }
  }

  /** Consume a newline (LF or CRLF). Returns true if consumed. */
  newline(): boolean {
    if (this.peek() === "\r") {
      this.advance();
      if (this.peek() === "\n") this.advance();
      return true;
    }
    if (this.peek() === "\n") {
      this.advance();
      return true;
    }
    return false;
  }
}

// ---------------------------------------------------------------------------
// Character predicates
// ---------------------------------------------------------------------------

export function isNameChar(c: string): boolean {
  return (
    c !== " " &&
    c !== "\t" &&
    c !== ";" &&
    c !== "." &&
    c !== "\n" &&
    c !== "\r"
  );
}

export function isTflTermChar(c: string): boolean {
  return (
    isNameChar(c) &&
    c !== "+" &&
    c !== "-" &&
    c !== "*" &&
    c !== "?" &&
    c !== "@" &&
    c !== "<" &&
    c !== ">" &&
    c !== "(" &&
    c !== ")"
  );
}

// ---------------------------------------------------------------------------
// Term parsers
// ---------------------------------------------------------------------------

function tflTermP(p: ParserState): Term | null {
  const s = p.save();
  // Check for "-" prefix (complement in algebraic mode)
  if (!p.eof && p.peek() === "-") {
    p.advance();
    const inner = tflTermP(p);
    if (inner !== null) return TermComp(inner);
    p.restore(s);
    return null;
  }
  const name = p.takeWhile1(isTflTermChar);
  if (name === null) {
    p.restore(s);
    return null;
  }
  return TermName(name);
}

function englishTermP(p: ParserState): Term | null {
  if (p.symbol("non-")) {
    const inner = englishTermP(p);
    if (inner !== null) return TermComp(inner);
    return null;
  }
  const name = p.takeWhile1(isTflTermChar);
  if (name === null) return null;
  p.sc();
  return TermName(name);
}

/** Parse optional positional subscripts: <1>, <1,2>, etc. */
function positionsP(p: ParserState): number[] {
  if (p.eof || p.peek() !== "<") return [];
  p.advance(); // consume '<'
  const nums: number[] = [];
  const first = parseDecimal(p);
  if (first === null) return [];
  nums.push(first);
  while (!p.eof && p.peek() === ",") {
    p.advance(); // consume ','
    const n = parseDecimal(p);
    if (n === null) break;
    nums.push(n);
  }
  if (!p.eof && p.peek() === ">") {
    p.advance(); // consume '>'
  }
  return nums;
}

function parseDecimal(p: ParserState): number | null {
  let digits = "";
  while (!p.eof && p.peek() >= "0" && p.peek() <= "9") {
    digits += p.advance();
  }
  return digits.length === 0 ? null : parseInt(digits, 10);
}

// ---------------------------------------------------------------------------
// Algebraic syntax
// ---------------------------------------------------------------------------

function signCharP(p: ParserState): WildSign | null {
  const ch = p.peek();
  if (ch === "+") {
    p.advance();
    return Fixed(Sign.Plus);
  }
  if (ch === "-") {
    p.advance();
    return Fixed(Sign.Minus);
  }
  if (ch === "*") {
    p.advance();
    return Wild;
  }
  return null;
}

function algebraicSignedTermP(p: ParserState): SignedTerm | null {
  const s = p.save();
  const sign = signCharP(p);
  if (sign === null) {
    p.restore(s);
    return null;
  }
  p.hspace();
  // Try compound first, then atomic
  const compound = compoundTermExprP(p);
  let te: TermExpr;
  if (compound !== null) {
    te = compound;
  } else {
    const t = tflTermP(p);
    if (t === null) {
      p.restore(s);
      return null;
    }
    te = Atomic(t);
  }
  const positions = positionsP(p);
  p.sc();
  return { sign, termExpr: te, positions };
}

/** Parse a compound term expression: (A + B) */
function compoundTermExprP(p: ParserState): TermExpr | null {
  const s = p.save();
  if (p.eof || p.peek() !== "(") {
    return null;
  }
  p.advance(); // consume '('
  p.sc();
  const first = compoundElementP(p);
  if (first === null) {
    p.restore(s);
    return null;
  }
  const rest: SignedTerm[] = [];
  while (true) {
    const s2 = p.save();
    p.sc();
    if (p.eof || p.peek() !== "+") {
      p.restore(s2);
      break;
    }
    p.advance(); // consume '+'
    p.sc();
    const elem = compoundElementP(p);
    if (elem === null) {
      p.restore(s);
      return null;
    }
    rest.push(elem);
  }
  if (rest.length === 0) {
    // Not a compound — need at least 2 elements
    p.restore(s);
    return null;
  }
  p.sc();
  if (p.eof || p.peek() !== ")") {
    p.restore(s);
    return null;
  }
  p.advance(); // consume ')'
  return Compound([first, ...rest]);
}

/** Parse a single element inside a compound: nested compound or atomic term. */
function compoundElementP(p: ParserState): SignedTerm | null {
  // Try nested compound
  const nested = compoundTermExprP(p);
  if (nested !== null) {
    return { sign: Fixed(Sign.Plus), termExpr: nested, positions: [] };
  }
  // Atomic term (implicit + sign)
  const t = tflTermP(p);
  if (t === null) return null;
  return { sign: Fixed(Sign.Plus), termExpr: Atomic(t), positions: [] };
}

function algebraicStatementP(p: ParserState): Statement | null {
  const terms: SignedTerm[] = [];
  let st = algebraicSignedTermP(p);
  while (st !== null) {
    terms.push(st);
    st = algebraicSignedTermP(p);
  }
  return terms.length === 0 ? null : { terms };
}

// ---------------------------------------------------------------------------
// Separator
// ---------------------------------------------------------------------------

function separator(p: ParserState): boolean {
  if (p.symbol(";")) return true;
  if (p.newline()) {
    p.sc();
    return true;
  }
  return false;
}

// ---------------------------------------------------------------------------
// Regimented English syntax
// ---------------------------------------------------------------------------

/** A term position in an English statement: a term or a term hole. */
type EngTerm =
  | { readonly tag: "term"; readonly term: Term }
  | { readonly tag: "hole"; readonly site: HoleSite };

/** A predicate: a term expression or a term hole. */
type EngPred =
  | { readonly tag: "expr"; readonly expr: TermExpr }
  | { readonly tag: "hole"; readonly site: HoleSite };

type EngTermParser = (p: ParserState) => EngTerm | null;

/** Term positions of a concrete statement: holes are not accepted. */
function concreteEngTermP(p: ParserState): EngTerm | null {
  const t = englishTermP(p);
  return t === null ? null : { tag: "term", term: t };
}

/** Term positions of a statement that may hold term holes (`?`). */
function holeEngTermP(p: ParserState): EngTerm | null {
  if (!p.eof && p.peek() === "?") {
    const site: HoleSite = {
      pos: { posLine: p.line, posCol: p.col },
      syntax: "english",
    };
    p.advance();
    p.sc();
    return { tag: "hole", site };
  }
  return concreteEngTermP(p);
}

function engPred(t: EngTerm): EngPred {
  return t.tag === "term" ? { tag: "expr", expr: Atomic(t.term) } : t;
}

function slot(
  sign: WildSign,
  pred: EngPred,
  positions: readonly number[],
): SignedTermH {
  return pred.tag === "expr"
    ? { tag: "ConcreteSTH", st: { sign, termExpr: pred.expr, positions } }
    : {
        tag: "OpenSTH",
        sign,
        term: { tag: "TermHole", site: pred.site },
        positions: {
          tag: "Positions",
          items: positions.map((pos) => ({ tag: "KnownPos", pos })),
        },
      };
}

/** Parse a quantified term: every/no/some/* followed by a term. */
function quantifiedTermP(
  p: ParserState,
  termP: EngTermParser,
): { sign: WildSign; term: EngTerm } | null {
  const s = p.save();
  if (p.symbol("every") || p.symbol("no")) {
    const t = termP(p);
    if (t !== null) return { sign: Fixed(Sign.Minus), term: t };
    p.restore(s);
    return null;
  }
  p.restore(s);
  if (p.symbol("some")) {
    const t = termP(p);
    if (t !== null) return { sign: Fixed(Sign.Plus), term: t };
    p.restore(s);
    return null;
  }
  p.restore(s);
  if (!p.eof && p.peek() === "*") {
    p.advance();
    p.sc();
    const t = termP(p);
    if (t !== null) return { sign: Wild, term: t };
    p.restore(s);
    return null;
  }
  return null;
}

/**
 * Try to parse a relational predicate after "is": Name-of (active)
 * or Name-by (passive), followed by a quantified object term.
 * Returns null if no relational suffix found.
 */
function relationalAfterIs(
  p: ParserState,
  termP: EngTermParser,
  subjSign: WildSign,
  subj: EngTerm,
): SignedTermH[] | null {
  const s = p.save();
  // Read the relation name (stops before '-')
  const relName = p.takeWhile1(isTflTermChar);
  if (relName === null) {
    p.restore(s);
    return null;
  }
  // Check for -of or -by suffix
  const remaining = p.input.substring(p.pos);
  const active = remaining.startsWith("-of");
  if (active || remaining.startsWith("-by")) {
    p.pos += 3;
    p.col += 3;
    p.sc();
    const obj = quantifiedTermP(p, termP);
    if (obj !== null) {
      // Active: subject pos 1, object pos 2. Passive: the reverse.
      const [subjPos, objPos] = active ? [[1], [2]] : [[2], [1]];
      return [
        slot(subjSign, engPred(subj), subjPos),
        slot(Fixed(Sign.Plus), engPred({ tag: "term", term: TermName(relName) }), [1, 2]),
        slot(obj.sign, engPred(obj.term), objPos),
      ];
    }
  }
  p.restore(s);
  return null;
}

type PredicateResult = { pSign: Sign; pred: EngPred };

function conjunction(terms: Term[]): EngPred {
  return {
    tag: "expr",
    expr: Compound(
      terms.map((t) => ({
        sign: Fixed(Sign.Plus),
        termExpr: Atomic(t),
        positions: [],
      })),
    ),
  };
}

/** Parse an English predicate: compound conjunction or atomic term. */
function englishPredicateP(
  p: ParserState,
  termP: EngTermParser,
  defaultSign: Sign,
): PredicateResult | null {
  // Try compound: "X and Y"
  const s = p.save();
  const first = englishTermP(p);
  if (first !== null && p.symbol("and")) {
    const terms: Term[] = [first];
    const t2 = englishTermP(p);
    if (t2 !== null) {
      terms.push(t2);
      while (p.symbol("and")) {
        const tn = englishTermP(p);
        if (tn === null) break;
        terms.push(tn);
      }
      return { pSign: Sign.Plus, pred: conjunction(terms) };
    }
  }
  p.restore(s);
  // Atomic fallback
  const pred = termP(p);
  if (pred === null) return null;
  return { pSign: defaultSign, pred: engPred(pred) };
}

/** Parse a negated predicate: "(both non-X and non-Y)" or atomic. */
function englishNegatedPredicateP(
  p: ParserState,
  termP: EngTermParser,
): PredicateResult | null {
  const s = p.save();
  if (p.symbol("(") && p.symbol("both")) {
    const terms: Term[] = [];
    const first = englishTermP(p);
    if (first !== null) {
      terms.push(first);
      while (p.symbol("and")) {
        const tn = englishTermP(p);
        if (tn === null) break;
        terms.push(tn);
      }
      if (p.symbol(")") && terms.length >= 2) {
        return { pSign: Sign.Minus, pred: conjunction(terms) };
      }
    }
  }
  p.restore(s);
  // Atomic fallback
  const pred = termP(p);
  if (pred === null) return null;
  return { pSign: Sign.Minus, pred: engPred(pred) };
}

/**
 * Parse an English statement, given the parser for its term positions:
 * every S is P, no S is P, some S is [not] P, * T is [not] P.
 */
function englishSlotsP(
  p: ParserState,
  termP: EngTermParser,
): SignedTermH[] | null {
  const s = p.save();
  let subjSign: WildSign;
  let predSign = Sign.Plus;
  let allowNot = false;
  if (p.symbol("every")) {
    subjSign = Fixed(Sign.Minus);
  } else if (p.symbol("no")) {
    subjSign = Fixed(Sign.Minus);
    predSign = Sign.Minus;
  } else if (p.symbol("some")) {
    subjSign = Fixed(Sign.Plus);
    allowNot = true;
  } else if (!p.eof && p.peek() === "*") {
    p.advance();
    p.sc();
    subjSign = Wild;
    allowNot = true;
  } else {
    return null;
  }
  const subj = termP(p);
  if (subj === null || !p.symbol("is")) {
    p.restore(s);
    return null;
  }
  const rel = relationalAfterIs(p, termP, subjSign, subj);
  if (rel !== null) return rel;
  const neg = allowNot && p.symbol("not");
  const predResult = neg
    ? englishNegatedPredicateP(p, termP)
    : englishPredicateP(p, termP, predSign);
  if (predResult === null) {
    p.restore(s);
    return null;
  }
  return [
    slot(subjSign, engPred(subj), []),
    slot(Fixed(predResult.pSign), predResult.pred, []),
  ];
}

function englishStatementP(p: ParserState): Statement | null {
  const slots = englishSlotsP(p, concreteEngTermP);
  if (slots === null) return null;
  const terms: SignedTerm[] = [];
  for (const sth of slots) {
    if (sth.tag !== "ConcreteSTH") return null;
    terms.push(sth.st);
  }
  return { terms };
}

/**
 * Parse an English statement in which the subject, an atomic predicate
 * or a relational object may be a term hole (`?`).
 */
function englishStatementHP(p: ParserState): StatementH | null {
  const terms = englishSlotsP(p, holeEngTermP);
  return terms === null ? null : { tag: "StmtH", terms };
}

// ---------------------------------------------------------------------------
// Unified parsers
// ---------------------------------------------------------------------------

function statementP(p: ParserState): Statement | null {
  // Try English first (unambiguous keywords), then algebraic
  const s = p.save();
  const eng = englishStatementP(p);
  if (eng !== null) return eng;
  p.restore(s);
  return algebraicStatementP(p);
}

function statementsWithConclusionP(
  p: ParserState,
  stmtParser: (p: ParserState) => Statement | null,
): Statement[] | null {
  const hasConcMarker = p.symbol("∴") || p.symbol("therefore");
  const stmt = stmtParser(p);
  if (stmt === null) return null;
  if (hasConcMarker) return [stmt];
  const s = p.save();
  if (separator(p)) {
    const rest = statementsWithConclusionP(p, stmtParser);
    if (rest !== null) return [stmt, ...rest];
  }
  p.restore(s);
  return [stmt];
}

function algebraicInferenceP(p: ParserState): Inference | null {
  const first = algebraicStatementP(p);
  if (first === null) return null;
  if (!separator(p)) return null;
  const rest = statementsWithConclusionP(p, algebraicStatementP);
  if (rest === null) return null;
  const all = [first, ...rest];
  return {
    premises: all.slice(0, -1),
    conclusion: all[all.length - 1],
  };
}

function englishInferenceP(p: ParserState): Inference | null {
  const first = englishStatementP(p);
  if (first === null) return null;
  if (!separator(p)) return null;
  const rest = statementsWithConclusionP(p, englishStatementP);
  if (rest === null) return null;
  const all = [first, ...rest];
  return {
    premises: all.slice(0, -1),
    conclusion: all[all.length - 1],
  };
}

function inferenceP(p: ParserState): Inference | null {
  const s = p.save();
  const eng = englishInferenceP(p);
  if (eng !== null) return eng;
  p.restore(s);
  return algebraicInferenceP(p);
}

// ---------------------------------------------------------------------------
// Hole-aware parsers
// ---------------------------------------------------------------------------

/**
 * Parse subscripts that may hold holes: `<1,?>` has one unknown index,
 * `<?>` stands for the whole list. Returns null on malformed subscripts.
 */
function positionsHP(p: ParserState): PositionsH | null {
  if (p.eof || p.peek() !== "<") return { tag: "Positions", items: [] };
  p.advance(); // consume '<'
  const items: PosH[] = [];
  for (;;) {
    if (!p.eof && p.peek() === "?") {
      items.push({ tag: "PosHole", at: { posLine: p.line, posCol: p.col } });
      p.advance();
    } else {
      const n = parseDecimal(p);
      if (n === null) return null;
      items.push({ tag: "KnownPos", pos: n });
    }
    if (!p.eof && p.peek() === ",") {
      p.advance();
      continue;
    }
    break;
  }
  if (p.eof || p.peek() !== ">") return null;
  p.advance(); // consume '>'
  if (items.length === 1 && items[0].tag === "PosHole") {
    return { tag: "AllPositionsHole", at: items[0].at };
  }
  return { tag: "Positions", items };
}

/**
 * Parse an algebraic signed term that may be a hole:
 * `+ ?`, `+ ?<1>` (term unknown), `+ Love<1,?>`, `+ Girl<?>` (subscripts
 * unknown), `+ ?<?>` (both) or a bare `?` (sign and term both unknown).
 */
function signedTermHP(p: ParserState): SignedTermH | null {
  if (p.symbol("?")) {
    return { tag: "HoleSTH" };
  }
  const s = p.save();
  const sign = signCharP(p);
  if (sign === null) {
    p.restore(s);
    return null;
  }
  p.hspace();
  let term: TermH;
  if (!p.eof && p.peek() === "?") {
    const site: HoleSite = {
      pos: { posLine: p.line, posCol: p.col },
      syntax: "algebraic",
    };
    p.advance();
    term = { tag: "TermHole", site };
  } else {
    const compound = compoundTermExprP(p);
    const atomic = compound === null ? tflTermP(p) : null;
    if (compound === null && atomic === null) {
      p.restore(s);
      return null;
    }
    term = { tag: "KnownTerm", expr: compound ?? Atomic(atomic!) };
  }
  const positions = positionsHP(p);
  if (positions === null) {
    p.restore(s);
    return null;
  }
  p.sc();
  if (term.tag === "KnownTerm" && positions.tag === "Positions") {
    const known: number[] = [];
    for (const ph of positions.items) {
      if (ph.tag === "KnownPos") known.push(ph.pos);
    }
    if (known.length === positions.items.length) {
      return {
        tag: "ConcreteSTH",
        st: { sign, termExpr: term.expr, positions: known },
      };
    }
  }
  return { tag: "OpenSTH", sign, term, positions };
}

export function statementHP(p: ParserState): StatementH | null {
  // Whole-statement hole: a lone '?'. Among other terms, '?' is a
  // signed-term hole.
  const s = p.save();
  if (p.symbol("?")) {
    if (p.eof || p.peek() === "\n" || p.peek() === "\r" || p.peek() === ";") {
      return { tag: "WholeStmtH" };
    }
    p.restore(s);
  }
  // Try English (term holes allowed)
  const eng = englishStatementHP(p);
  if (eng !== null) return eng;
  p.restore(s);
  // Algebraic with possible holes
  const terms: SignedTermH[] = [];
  let th = signedTermHP(p);
  while (th !== null) {
    terms.push(th);
    th = signedTermHP(p);
  }
  return terms.length === 0 ? null : { tag: "StmtH", terms };
}

function holeStatementsWithConclusionP(p: ParserState): StatementH[] | null {
  const hasConcMarker = p.symbol("∴") || p.symbol("therefore");
  const stmt = statementHP(p);
  if (stmt === null) return null;
  if (hasConcMarker) return [stmt];
  const s = p.save();
  if (separator(p)) {
    const rest = holeStatementsWithConclusionP(p);
    if (rest !== null) return [stmt, ...rest];
  }
  p.restore(s);
  return [stmt];
}

export function inferenceHP(p: ParserState): InferenceH | null {
  const first = statementHP(p);
  if (first === null) return null;
  if (!separator(p)) return null;
  const rest = holeStatementsWithConclusionP(p);
  if (rest === null) return null;
  const all = [first, ...rest];
  return {
    premises: all.slice(0, -1),
    conclusion: all[all.length - 1],
  };
}

// ---------------------------------------------------------------------------
// Top-level parse functions
// ---------------------------------------------------------------------------

export function parseStatement(input: string): Statement | ParseError {
  const p = new ParserState(input);
  p.sc();
  const stmt = statementP(p);
  if (stmt === null) return p.error("Expected a statement");
  p.sc();
  if (!p.eof) return p.error("Unexpected input after statement");
  return stmt;
}

export function parseInference(input: string): Inference | ParseError {
  const p = new ParserState(input);
  p.sc();
  const inf = inferenceP(p);
  if (inf === null) return p.error("Expected an inference");
  p.sc();
  if (!p.eof) return p.error("Unexpected input after inference");
  return inf;
}

export function parseStatementH(input: string): StatementH | ParseError {
  const p = new ParserState(input);
  p.sc();
  const stmt = statementHP(p);
  if (stmt === null)
    return p.error("Expected a statement (with possible holes)");
  p.sc();
  if (!p.eof) return p.error("Unexpected input after statement");
  return stmt;
}

export function parseInferenceH(input: string): InferenceH | ParseError {
  const p = new ParserState(input);
  p.sc();
  const inf = inferenceHP(p);
  if (inf === null)
    return p.error("Expected an inference (with possible holes)");
  p.sc();
  if (!p.eof) return p.error("Unexpected input after inference");
  return inf;
}
