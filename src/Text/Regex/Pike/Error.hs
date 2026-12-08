-- | Error types and rendering.
--
-- Every failure of pattern compilation is a value of 'Error'. Spans
-- are byte offsets into the UTF-8 encoding of the pattern text.
module Text.Regex.Pike.Error
  ( Span (..)
  , Error (..)
  , ParseErrorKind (..)
  , errorSpan
  , errorMessage
  , renderError
  ) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- | A half-open range of byte offsets, @[spanStart, spanEnd)@.
data Span = Span
  { spanStart :: !Int
  , spanEnd :: !Int
  }
  deriving (Eq, Ord, Show)

-- | A compilation or template failure.
data Error
  = -- | A syntax error at the given span.
    ParseError
      { eSpan :: !Span
      , eKind :: !ParseErrorKind
      }
  | -- | The estimated program size exceeds the configured cap.
    ProgramTooLarge
      { eCap :: !Int
      , eEstimated :: !Int
      , eSpan :: !Span
      }
  | -- | A construct outside the supported syntax, with a hint
    -- naming a supported alternative where one exists.
    Unsupported
      { eSpan :: !Span
      , eFeature :: !T.Text
      , eHint :: !T.Text
      }
  | -- | Invalid UTF-8 in a 'Data.ByteString.ByteString' input, at
    -- the given byte offset.
    InvalidUtf8
      { eOffset :: !Int
      }
  | -- | An invalid replacement template.
    InvalidTemplate
      { eSpan :: !Span
      , eMessage :: !T.Text
      }
  deriving (Eq, Show)

-- | The class of a syntax error.
data ParseErrorKind
  = UnclosedClass
  | UnclosedGroup
  | UnclosedCountedRepetition
  | BadRepeat !T.Text
  | RepeatCountTooLarge !Int
  | RepetitionMissingExpression
  | BadEscape !T.Text
  | BadProperty !T.Text
  | UnicodeNotAllowed
  | BadFlag !Char
  | InvalidRange !T.Text
  | InvalidGroupName !T.Text
  | DuplicateGroupName !T.Text
  | NestingTooDeep
  | UnexpectedEnd
  | UnexpectedChar !Char
  deriving (Eq, Show)

-- | The span an error refers to, if it has one.
errorSpan :: Error -> Maybe Span
errorSpan (ParseError s _) = Just s
errorSpan (ProgramTooLarge _ _ s) = Just s
errorSpan (Unsupported s _ _) = Just s
errorSpan (InvalidUtf8 _) = Nothing
errorSpan (InvalidTemplate s _) = Just s

-- | A one-line description of the error.
errorMessage :: Error -> T.Text
errorMessage (ParseError _ kind) = kindMessage kind
errorMessage (ProgramTooLarge cap est _) =
  "compiled program would exceed the limit of "
    <> T.pack (show cap)
    <> " instructions (estimated at least "
    <> T.pack (show est)
    <> "); simplify the pattern or raise optMaxProgramSize"
errorMessage (Unsupported _ feature hint) =
  feature <> " is not supported: " <> hint
errorMessage (InvalidUtf8 off) =
  "invalid UTF-8 at byte offset " <> T.pack (show off)
errorMessage (InvalidTemplate _ msg) = msg

kindMessage :: ParseErrorKind -> T.Text
kindMessage UnclosedClass = "unclosed character class"
kindMessage UnclosedGroup = "unclosed group"
kindMessage UnclosedCountedRepetition = "unclosed counted repetition"
kindMessage (BadRepeat msg) = msg
kindMessage (RepeatCountTooLarge n) =
  "repetition count "
    <> T.pack (show n)
    <> " exceeds the limit of 1000000"
kindMessage RepetitionMissingExpression =
  "repetition operator missing expression"
kindMessage (BadEscape msg) = msg
kindMessage (BadProperty name) =
  "unrecognized Unicode property: " <> name
kindMessage UnicodeNotAllowed =
  "Unicode property classes are not allowed when Unicode mode is disabled"
kindMessage (BadFlag c) = "unrecognized flag: " <> T.singleton c
kindMessage (InvalidRange msg) = msg
kindMessage (InvalidGroupName msg) = msg
kindMessage (DuplicateGroupName name) =
  "duplicate capture group name: " <> name
kindMessage NestingTooDeep =
  "pattern nesting exceeds the limit of 128"
kindMessage UnexpectedEnd = "unexpected end of pattern"
kindMessage (UnexpectedChar c) =
  "unexpected character: " <> T.singleton c

-- | Render an error against the pattern text, with a caret
-- underline at the error span.
renderError :: T.Text -> Error -> T.Text
renderError pat err =
  case errorSpan err of
    Nothing -> errorMessage err
    Just (Span s e) ->
      let bytes = TE.encodeUtf8 pat
          col = charIndex bytes s
          width = max 1 (charIndex bytes e - col)
          caretLine =
            T.replicate col " " <> T.replicate width "^"
       in T.unlines
            [ errorMessage err
            , "    " <> pat
            , "    " <> caretLine
            ]

-- | Number of code points in the first @n@ bytes of a UTF-8 string.
charIndex :: BS.ByteString -> Int -> Int
charIndex bs n =
  BS.length (BS.filter isLead (BS.take n bs))
  where
    isLead b = b < 0x80 || b >= 0xC0
