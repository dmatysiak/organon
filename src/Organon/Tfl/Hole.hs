module Organon.Tfl.Hole
  ( HoleSyntax (..),
    HoleSite (..),
    TermH (..),
    PosH (..),
    PositionsH (..),
    SignedTermH (..),
    StatementH (..),
    InferenceH (..),
    Filling (..),
    HoleSolution (..),
    solveHoles,
  )
where

import Control.Monad (guard)
import Data.List (nub)
import Organon.Common.Types (SrcPos)
import Organon.Tfl.Types
import Organon.Tfl.Validity (ValidationResult (..), validate)

-- | The surface syntax a term hole was written in. A fill is rendered in
-- the same syntax (@-P@ versus @non-P@).
data HoleSyntax = AlgebraicHole | EnglishHole
  deriving stock (Eq, Show)

-- | Where a term hole sits in the source: the position of its @?@.
data HoleSite = HoleSite
  { holePos :: SrcPos,
    holeSyntax :: HoleSyntax
  }
  deriving stock (Eq, Show)

-- | The term of an open signed term.
data TermH
  = KnownTerm TermExpr
  | -- | An unknown atomic term: @?@.
    TermHole HoleSite
  deriving stock (Eq, Show)

-- | One subscript of an open signed term.
data PosH
  = KnownPos Int
  | -- | An unknown subscript: the @?@ in @\<1,?\>@.
    PosHole SrcPos
  deriving stock (Eq, Show)

-- | The subscripts of an open signed term.
data PositionsH
  = -- | A list of fixed length, possibly empty: @\<1,?\>@.
    PositionsH [PosH]
  | -- | An unknown, non-empty list of any length: @\<?\>@.
    AllPositionsHole SrcPos
  deriving stock (Eq, Show)

-- | A signed term that may be a hole.
data SignedTermH
  = ConcreteSTH SignedTerm
  | -- | Sign known; the term or some subscripts unknown:
    -- @+ ?@, @every ? is P@, @+ Love\<1,?\>@, @+ Girl\<?\>@, @+ ?\<?\>@.
    OpenSTH WildSign TermH PositionsH
  | -- | Sign and term both unknown: a bare @?@.
    HoleSTH
  deriving stock (Eq, Show)

-- | A statement that may contain holes, or be entirely unknown.
data StatementH
  = StmtH [SignedTermH]
  | WholeStmtH
  deriving stock (Eq, Show)

-- | An inference with possible holes in statements.
data InferenceH = InfH
  { premises :: [StatementH],
    conclusion :: StatementH
  }
  deriving stock (Eq, Show)

-- | The value found for one hole.
data Filling
  = TermFilling HoleSite Term
  | -- | The subscripts that replace one @?@ inside @\<…\>@: a single
    -- index for a 'PosHole', the whole list for an 'AllPositionsHole'.
    PositionFilling SrcPos [Int]
  deriving stock (Eq, Show)

-- | One way to fill every term and subscript hole so that the inference
-- validates.
data HoleSolution = HoleSolution
  { -- | The value chosen for each hole, in source order.
    solFillings :: [Filling],
    solInference :: Inference
  }
  deriving stock (Eq, Show)

-- | Upper bound on the number of assignments 'solveHoles' will try.
maxAssignments :: Integer
maxAssignments = 10000

-- | Solve the term and subscript holes of an inference.
--
-- An open signed term ranges over the (term, subscripts) pairs that occur
-- concretely in the inference and agree with its known parts. A term hole
-- takes atomic terms only. Every assignment is validated and the valid
-- ones are returned.
--
-- Returns 'Nothing' when the inference has no open signed term, has a
-- hole of another kind, or has more than 'maxAssignments' candidate
-- assignments.
solveHoles :: InferenceH -> Maybe [HoleSolution]
solveHoles (InfH premHs conclH) = do
  premSlots <- traverse openSlots premHs
  conclSlots <- openSlots conclH
  let slots = concat premSlots ++ conclSlots
      occurrences = nub [(termExpr st, positions st) | ConcreteSTH st <- slots]
      candidates t ps =
        [ (te, ps', termFilling t te ++ positionFillings ps ps')
          | (te, ps') <- occurrences,
            termFits t te,
            positionsFit ps ps'
        ]
      options (ConcreteSTH st) = [(st, [])]
      options (OpenSTH s t ps) =
        [(SignedTerm s te ps', fillings) | (te, ps', fillings) <- candidates t ps]
      options HoleSTH = []
      openChoices = [toInteger (length (candidates t ps)) | OpenSTH _ t ps <- slots]
  guard (not (null openChoices))
  guard (product openChoices <= maxAssignments)
  pure
    [ HoleSolution (concatMap snd (concat prems ++ concl)) inf
      | prems <- traverse (traverse options) premSlots,
        concl <- traverse options conclSlots,
        let inf = Inference (map (Statement . map fst) prems) (Statement (map fst concl)),
        Valid _ <- [validate inf]
    ]
  where
    openSlots (StmtH sths) | HoleSTH `notElem` sths = Just sths
    openSlots _ = Nothing

    termFits (KnownTerm te') te = te == te'
    termFits (TermHole _) (Atomic _) = True
    termFits (TermHole _) (Compound _) = False

    positionsFit (AllPositionsHole _) ps = not (null ps)
    positionsFit (PositionsH phs) ps = length phs == length ps && and (zipWith posFits phs ps)

    posFits (KnownPos n) p = n == p
    posFits (PosHole _) _ = True

    termFilling (TermHole site) (Atomic t) = [TermFilling site t]
    termFilling _ _ = []

    positionFillings (AllPositionsHole at) ps = [PositionFilling at ps]
    positionFillings (PositionsH phs) ps = [PositionFilling at [p] | (PosHole at, p) <- zip phs ps]
