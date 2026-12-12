module Organon.Tfl.Parser
  ( -- * Parser type
    Parser,
    getPos,

    -- * Whitespace
    sc,
    lineComment,
    lexeme,
    symbol,

    -- * Term parsers
    isNameChar,
    isTflTermChar,
    tflTermP,

    -- * Algebraic syntax
    signCharP,
    algebraicSignedTermP,
    algebraicStatementP,
    algebraicInferenceP,

    -- * Regimented English syntax
    englishStatementP,
    englishInferenceP,

    -- * Unified parsers
    statementP,
    inferenceP,
    separator,

    -- * Parse functions
    parseStatement,
    parseInference,

    -- * Hole-aware parsers
    signedTermHP,
    statementHP,
    inferenceHP,
    parseStatementH,
    parseInferenceH,
  )
where

import Control.Monad (void)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void, absurd)
import Organon.Common.Types (SrcPos (..))
import Organon.Tfl.Hole
  ( HoleSite (..),
    HoleSyntax (..),
    InferenceH (..),
    PosH (..),
    PositionsH (..),
    SignedTermH (..),
    StatementH (..),
    TermH (..),
  )
import Organon.Tfl.Types
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L

-- ---------------------------------------------------------------------------
-- Parser type and whitespace
-- ---------------------------------------------------------------------------

-- | Megaparsec parser over 'Text' input.
type Parser = Parsec Void Text

-- | Current source position (1-indexed line and column).
getPos :: Parser SrcPos
getPos = do
  sp <- getSourcePos
  pure (SrcPos (unPos (sourceLine sp)) (unPos (sourceColumn sp)))

-- | Line comment starting with @--@.
lineComment :: Parser ()
lineComment = L.skipLineComment "--"

-- | Consume horizontal whitespace (spaces, tabs) and line comments.
-- Does not consume newlines.
sc :: Parser ()
sc = L.space (void $ some (char ' ' <|> char '\t')) lineComment empty

-- | Lexeme wrapper: parse @p@ then consume trailing whitespace.
lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

-- | Case-insensitive symbol followed by whitespace.
symbol :: Text -> Parser Text
symbol = L.symbol' sc

-- ---------------------------------------------------------------------------
-- Term parsers
-- ---------------------------------------------------------------------------

-- | Characters valid in a name (proof names, namespace names, etc.).
isNameChar :: Char -> Bool
isNameChar c =
  c /= ' '
    && c /= '\t'
    && c /= ';'
    && c /= '.'
    && c /= '\n'
    && c /= '\r'

-- | Characters valid in a TFL term name.
-- Excludes whitespace, separators, sign characters and holes.
isTflTermChar :: Char -> Bool
isTflTermChar c =
  c /= ' '
    && c /= '\t'
    && c /= ';'
    && c /= '.'
    && c /= '\n'
    && c /= '\r'
    && c /= '+'
    && c /= '-'
    && c /= '*'
    && c /= '?'
    && c /= '@'
    && c /= '<'
    && c /= '>'
    && c /= '('
    && c /= ')'

-- | Parse a TFL term in algebraic mode. Terms are recursive:
--   term ::= '-' term | name
-- A leading @-@ marks complementation; the base case is a bare name.
tflTermP :: Parser Term
tflTermP = do
  isComp <- option False (True <$ char '-')
  if isComp
    then TermComp <$> tflTermP
    else do
      name <- takeWhile1P (Just "term character") isTflTermChar
      pure (TermName name)

-- | Parse optional positional subscripts: @\<1\>@, @\<1,2\>@, etc.
-- Returns an empty list if no subscripts are present.
positionsP :: Parser [Int]
positionsP =
  option [] $ do
    _ <- char '<'
    first <- L.decimal
    rest <- many (char ',' *> L.decimal)
    _ <- char '>'
    pure (first : rest)

-- ---------------------------------------------------------------------------
-- Algebraic syntax
-- ---------------------------------------------------------------------------

-- | Parse a sign character: @+@ → Plus, @-@ → Minus, @*@ → Wild.
-- Does not consume trailing whitespace (sign is glued to the term).
signCharP :: Parser WildSign
signCharP =
  choice
    [ Fixed Plus <$ char '+',
      Fixed Minus <$ char '-',
      Wild <$ char '*'
    ]

-- | Parse an algebraic signed term: sign character followed by a term
-- or a compound group @(A + B)@, with optional positional subscripts.
-- Terms are recursively defined: @-@ before a term marks complementation.
-- Examples: @+P@, @- S@, @*Socrates@, @- -P@ (complement), @+ Lover\<1,2\>@,
-- @+(Farmer + Gentleman)@, @-(-A + -B)@.
algebraicSignedTermP :: Parser SignedTerm
algebraicSignedTermP =
  lexeme (SignedTerm <$> signCharP <* hspace <*> termExprP <*> positionsP)

-- | Parse the term expression of an algebraic signed term: a compound
-- group or an atomic term.
termExprP :: Parser TermExpr
termExprP = try compoundTermExprP <|> (Atomic <$> tflTermP)

-- | Parse a compound term expression: @(A + B)@ where A and B are
-- signed terms (possibly themselves compound). The @+@ separator
-- inside the group is distinct from the sign prefix of each sub-term.
compoundTermExprP :: Parser TermExpr
compoundTermExprP = do
  _ <- char '('
  sc
  first <- compoundElementP
  rest <- some (try (sc *> char '+' *> sc *> compoundElementP))
  _ <- sc *> char ')'
  pure (Compound (first : rest))

-- | Parse a single element inside a compound group: either a nested
-- compound @(B + C)@ or an atomic term with an implicit @+@ sign.
-- Inner terms are unsigned in the surface syntax — they carry an
-- implicit positive sign unless prefixed with @non-@.
compoundElementP :: Parser SignedTerm
compoundElementP = do
  nested <- optional (try compoundTermExprP)
  case nested of
    Just te -> pure (SignedTerm (Fixed Plus) te [])
    Nothing -> do
      t <- tflTermP
      pure (SignedTerm (Fixed Plus) (Atomic t) [])

-- | Parse an algebraic statement: one or more algebraic signed terms.
algebraicStatementP :: Parser Statement
algebraicStatementP = Statement <$> some algebraicSignedTermP

-- | Separator between statements: semicolon or newline(s).
separator :: Parser ()
separator =
  ()
    <$ symbol ";"
      <|> ()
    <$ some newline
    <* sc

-- | Parse an algebraic inference: algebraic statements separated by
-- 'separator', with optional @∴@ or @therefore@ before the conclusion.
-- The last statement is the conclusion; there must be at least two statements.
algebraicInferenceP :: Parser Inference
algebraicInferenceP = do
  first <- algebraicStatementP
  _ <- separator
  rest <- statementsWithConclusionP algebraicStatementP
  let allStmts = first : rest
  pure
    Inference
      { premises = init allStmts,
        conclusion = last allStmts
      }

-- ---------------------------------------------------------------------------
-- Regimented English syntax
-- ---------------------------------------------------------------------------

-- | Parse a term in English mode: recursive @non-@ prefix (with whitespace
-- handling) followed by a term name, consumed as a lexeme.
englishTermP :: Parser Term
englishTermP = do
  isComp <- option False (True <$ symbol "non-")
  if isComp
    then TermComp <$> englishTermP
    else do
      name <- lexeme (takeWhile1P (Just "term character") isTflTermChar)
      pure (TermName name)

-- | A term position in an English statement: a term, or a hole of type @h@.
-- Concrete parsing uses @h ~ 'Void'@, so holes cannot occur.
type EngTerm h = Either h Term

-- | A parsed signed term, or a term hole with its sign and positions.
type Slot h = Either (h, WildSign, [Int]) SignedTerm

slot :: WildSign -> Either h TermExpr -> [Int] -> Slot h
slot s (Right te) ps = Right (SignedTerm s te ps)
slot s (Left h) ps = Left (h, s, ps)

-- | Parse a regimented English statement.
-- Desugars quantified forms to signed term pairs:
--
--   * @every S is P@     → @−S +P@
--   * @no S is P@        → @−S −P@
--   * @some S is P@      → @+S +P@
--   * @some S is not P@  → @+S −P@
--   * @* T is P@         → @*T +P@
--   * @* T is not P@     → @*T −P@
englishStatementP :: Parser Statement
englishStatementP =
  Statement . map (either (\(h, _, _) -> absurd h) id)
    <$> englishSlotsP (Right <$> englishTermP)

-- | Parse a regimented English statement in which the subject, an atomic
-- predicate or a relational object may be a term hole (@?@).
englishStatementHP :: Parser StatementH
englishStatementHP =
  StmtH . map (either (\(site, s, ps) -> OpenSTH s (TermHole site) (PositionsH (map KnownPos ps))) ConcreteSTH)
    <$> englishSlotsP (Left <$> lexeme (holeSiteP EnglishHole) <|> Right <$> englishTermP)

-- | Parse an English statement, given the parser for its term positions.
englishSlotsP :: Parser (EngTerm h) -> Parser [Slot h]
englishSlotsP termP = do
  (subjSign, predSign, allowNot) <-
    choice
      [ (Fixed Minus, Plus, False) <$ symbol "every",
        (Fixed Minus, Minus, False) <$ symbol "no",
        (Fixed Plus, Plus, True) <$ symbol "some",
        (Wild, Plus, True) <$ lexeme (char '*')
      ]
  subj <- termP
  _ <- symbol "is"
  try (relationalP termP subjSign subj) <|> monadicP subjSign subj predSign allowNot
  where
    monadicP subjSign subj predSign allowNot = do
      neg <- if allowNot then option False (True <$ symbol "not") else pure False
      (pSign, pExpr) <-
        if neg then englishNegatedPredicateP termP else englishPredicateP termP predSign
      pure [slot subjSign (Atomic <$> subj) [], slot (Fixed pSign) pExpr []]

-- | Parse a relational predicate after @is@: @Name-of@ (active) or
-- @Name-by@ (passive), followed by a quantified object term.
relationalP :: Parser (EngTerm h) -> WildSign -> EngTerm h -> Parser [Slot h]
relationalP termP subjSign subj = do
  -- The relation name stops before '-' since '-' is not isTflTermChar.
  relName <- takeWhile1P (Just "term character") isTflTermChar
  -- Active: subject pos 1, object pos 2. Passive: the reverse.
  (subjPos, objPos) <- ([1], [2]) <$ string "-of" <|> ([2], [1]) <$ string "-by"
  sc
  (objSign, obj) <- quantifiedTermP termP
  pure
    [ slot subjSign (Atomic <$> subj) subjPos,
      Right (SignedTerm (Fixed Plus) (Atomic (TermName relName)) [1, 2]),
      slot objSign (Atomic <$> obj) objPos
    ]

-- | Parse a quantified term: @every@, @no@, @some@, @*@ followed by a term.
-- Returns the sign and the term.
quantifiedTermP :: Parser (EngTerm h) -> Parser (WildSign, EngTerm h)
quantifiedTermP termP =
  choice
    [ (Fixed Minus,) <$> (symbol "every" *> termP),
      (Fixed Minus,) <$> (symbol "no" *> termP),
      (Fixed Plus,) <$> (symbol "some" *> termP),
      (Wild,) <$> (lexeme (char '*') *> termP)
    ]

-- | Parse an English predicate after @is@: either a compound conjunction
-- (@Farmer and Gentleman@) or a simple atomic term.
-- The default sign is used for atomic terms; compound terms always get
-- a positive sign (the conjunction is affirmed).
englishPredicateP :: Parser (EngTerm h) -> Sign -> Parser (Sign, Either h TermExpr)
englishPredicateP termP defaultSign =
  try (fmap Right <$> englishCompoundP) <|> ((defaultSign,) . fmap Atomic <$> termP)

-- | Parse a negated predicate after @is not@.
-- Handles @(both non-X and non-Y)@ for De Morgan disjunction,
-- or falls back to a simple negated atomic term.
englishNegatedPredicateP :: Parser (EngTerm h) -> Parser (Sign, Either h TermExpr)
englishNegatedPredicateP termP = try demorgan <|> ((Minus,) . fmap Atomic <$> termP)
  where
    demorgan = do
      _ <- symbol "("
      _ <- symbol "both"
      first <- englishTermP
      rest <- some (symbol "and" *> englishTermP)
      _ <- symbol ")"
      let mkElem t = SignedTerm (Fixed Plus) (Atomic t) []
      pure (Minus, Right (Compound (map mkElem (first : rest))))

-- | Parse an English compound conjunction: @X and Y@ (and optionally
-- more @and Z@ elements). Each element is an English term (possibly
-- complemented with @non-@).
englishCompoundP :: Parser (Sign, TermExpr)
englishCompoundP = do
  first <- englishTermP
  rest <- some (try (symbol "and" *> englishTermP))
  let mkElem t = SignedTerm (Fixed Plus) (Atomic t) []
  pure (Plus, Compound (map mkElem (first : rest)))

-- | Parse an English inference: English statements separated by
-- 'separator', with optional @∴@ or @therefore@ before the conclusion.
englishInferenceP :: Parser Inference
englishInferenceP = do
  first <- englishStatementP
  _ <- separator
  rest <- statementsWithConclusionP englishStatementP
  let allStmts = first : rest
  pure
    Inference
      { premises = init allStmts,
        conclusion = last allStmts
      }

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | Parse one or more statements (using the given statement parser)
-- separated by 'separator', with an optional @∴@ or @therefore@ marker
-- before the final statement.
statementsWithConclusionP :: Parser a -> Parser [a]
statementsWithConclusionP stmtP = do
  -- Try to parse the optional conclusion marker first
  hasConcMarker <- option False (True <$ (symbol "∴" <|> symbol "therefore"))
  s <- stmtP
  if hasConcMarker
    then pure [s]
    else do
      -- Either we're done (this is the last statement) or there's more
      more <- option Nothing (Just <$> (separator *> statementsWithConclusionP stmtP))
      case more of
        Nothing -> pure [s]
        Just rest -> pure (s : rest)

-- ---------------------------------------------------------------------------
-- Unified parsers
-- ---------------------------------------------------------------------------

-- | Parse a statement in either algebraic or English syntax.
-- English is tried first because its keywords (@every@, @no@, @some@,
-- @*…is@) are unambiguous and don't overlap with algebraic signs
-- except for @*@, which in English is always followed by a term then @is@.
statementP :: Parser Statement
statementP = try englishStatementP <|> algebraicStatementP

-- | Parse an inference. The entire inference must use one syntax
-- (algebraic or English); mixing is not allowed.
inferenceP :: Parser Inference
inferenceP = try englishInferenceP <|> algebraicInferenceP

-- ---------------------------------------------------------------------------
-- Top-level parse functions
-- ---------------------------------------------------------------------------

-- | Parse a statement from text.
parseStatement :: Text -> Either Text Statement
parseStatement input =
  case parse (sc *> statementP <* eof) "" input of
    Left err -> Left (T.pack (errorBundlePretty err))
    Right s -> Right s

-- | Parse an inference from text.
parseInference :: Text -> Either Text Inference
parseInference input =
  case parse (sc *> inferenceP <* eof) "" input of
    Left err -> Left (T.pack (errorBundlePretty err))
    Right i -> Right i

-- ---------------------------------------------------------------------------
-- Hole-aware parsers
-- ---------------------------------------------------------------------------

-- | Parse the @?@ of a term hole, recording where it sits.
holeSiteP :: HoleSyntax -> Parser HoleSite
holeSiteP syntax = flip HoleSite syntax <$> getPos <* char '?'

-- | Parse subscripts that may hold holes: @\<1,?\>@ has one unknown
-- index, @\<?\>@ stands for the whole list.
positionsHP :: Parser PositionsH
positionsHP =
  option (PositionsH []) $
    char '<'
      *> ( try (AllPositionsHole <$> getPos <* char '?' <* char '>')
             <|> (PositionsH <$> (posHP `sepBy1` char ',') <* char '>')
         )
  where
    posHP = PosHole <$> getPos <* char '?' <|> KnownPos <$> L.decimal

-- | Parse an algebraic signed term that may be a hole:
--
--   * @+ ?@, @- ?@, @* ?@, @+ ?\<1\>@ — sign known, term unknown;
--   * @+ Love\<1,?\>@, @+ Girl\<?\>@ — sign and term known, subscripts unknown;
--   * @+ ?\<?\>@ — sign known, term and subscripts unknown;
--   * @?@ — sign and term both unknown.
signedTermHP :: Parser SignedTermH
signedTermHP = lexeme (HoleSTH <$ char '?' <|> signed)
  where
    signed = do
      s <- signCharP
      hspace
      t <- TermHole <$> holeSiteP AlgebraicHole <|> KnownTerm <$> termExprP
      signedTermH s t <$> positionsHP
    signedTermH s (KnownTerm te) (PositionsH phs)
      | Just ps <- traverse knownPos phs = ConcreteSTH (SignedTerm s te ps)
    signedTermH s t ps = OpenSTH s t ps
    knownPos (KnownPos n) = Just n
    knownPos (PosHole _) = Nothing

-- | Parse a statement with possible holes, or a whole-statement hole.
-- A lone @?@ is a whole-statement hole; @?@ among other terms is a
-- signed-term hole.
statementHP :: Parser StatementH
statementHP =
  try (WholeStmtH <$ symbol "?" <* lookAhead statementEnd)
    <|> try englishStatementHP
    <|> (StmtH <$> some signedTermHP)
  where
    statementEnd = void eol <|> void (char ';') <|> eof

-- | Parse an inference with possible holes.
inferenceHP :: Parser InferenceH
inferenceHP = do
  first <- statementHP
  _ <- separator
  rest <- statementsWithConclusionP statementHP
  let allStmts = first : rest
  pure
    InfH
      { premises = init allStmts,
        conclusion = last allStmts
      }

-- | Parse a statement (with possible holes) from text.
parseStatementH :: Text -> Either Text StatementH
parseStatementH input =
  case parse (sc *> statementHP <* eof) "" input of
    Left err -> Left (T.pack (errorBundlePretty err))
    Right s -> Right s

-- | Parse an inference (with possible holes) from text.
parseInferenceH :: Text -> Either Text InferenceH
parseInferenceH input =
  case parse (sc *> inferenceHP <* eof) "" input of
    Left err -> Left (T.pack (errorBundlePretty err))
    Right i -> Right i
