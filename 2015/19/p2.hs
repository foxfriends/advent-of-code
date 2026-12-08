import Control.Monad.State
import Data.Graph
import Data.List
import Debug.Trace
import Text.Parsec
import Text.Parsec.Char

type Atom = String

atom = do
  lhs <- upper
  rhs <- optionMaybe lower
  return $ case rhs of
    Just rhs -> [lhs, rhs]
    Nothing -> [lhs]

replacement = do
  lhs <- atom <|> (singleton <$> char 'e')
  string " => "
  rhs <- many atom
  return (lhs, rhs)

parseq [] = return $ traceShowId 0
parseq (p : ps) = try $ do
  n <- p
  ns <- parseq ps
  return $ n + ns

makeParser replacements 0 source = unexpected "maxiumum depth reached"
makeParser replacements depth source =
  -- NOTE: difference with the trilogy implementation that makes this not work:
  -- we can't backtrack from a choice once it succeeds. (Trilogy seems to do the
  -- backtrack? Or I have a different bug)
  choice $
    (const 0 <$> traceShowId <$> string (traceShowId source))
      : [ parseq [(+ 1) <$> makeParser replacements (depth - 1) ch | ch <- to]
        | (from, to) <- replacements,
          from == source
        ]

spec = do
  replacements <- traceShowId <$> replacement `endBy` endOfLine
  endOfLine
  ans <- traceShowId <$> makeParser replacements 6 "e"
  endOfLine
  return ans

answer input =
  case parse spec "" input of
    Right ans -> ans
    Left err -> error $ show err

main = getContents >>= print . answer
