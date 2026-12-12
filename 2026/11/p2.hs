import Data.Either
import Data.List
import Text.Parsec

integer = try $ do
  sign <- option '+' (char '-')
  n <- read <$> many1 digit
  return $ case sign of
    '-' -> -n
    otherwis -> n

data Rule = Add Int | SubFrom Int | Sub Int

addFirst = try $ do
  string "acc + "
  n <- integer
  return $ Add n

addSecond = try $ do
  n <- integer
  string " + acc"
  return $ Add n

sub = try $ do
  string "acc - "
  n <- integer
  return $ Sub n

subFrom = try $ do
  n <- integer
  string " - acc"
  return $ SubFrom n

gt = try $ do
  string " if acc > "
  n <- integer
  return $ Gt n

lt = try $ do
  string " if acc < "
  n <- integer
  return $ Lt n

data Cond = Lt Int | Gt Int | All

instruction = do
  string "acc = "
  rule <- addFirst <|> addSecond <|> sub <|> subFrom
  cond <- lt <|> gt <|> (const All <$> eof)
  return (cond, rule)

merge ((l1, h1) : (l2, h2) : ds)
  | h1 + 1 >= l2 = merge ((l1, h2) : ds)
  | otherwise = (l1, h1) : merge ((l2, h2) : ds)
merge doms = doms

keepLt n (lo, hi)
  | hi < n = [(lo, hi)]
  | lo < n = [(lo, n - 1)]
  | otherwise = []

keepGt n (lo, hi)
  | lo > n = [(lo, hi)]
  | hi > n = [(n + 1, hi)]
  | otherwise = []

uneval (Add n) (l, h) =
  let a = l - n
      b = h - n
   in (min a b, max a b)
uneval (Sub n) (l, h) =
  let a = l + n
      b = h + n
   in (min a b, max a b)
uneval (SubFrom n) (l, h) =
  let a = n - l
      b = n - h
   in (min a b, max a b)

expand (Gt n, ins) domains =
  merge $ sort $ [new | dom <- domains, new <- keepGt n $ uneval ins dom] ++ [new | dom <- domains, new <- keepLt (n + 1) dom]
expand (Lt n, ins) domains =
  merge $ sort $ [new | dom <- domains, new <- keepLt n $ uneval ins dom] ++ [new | dom <- domains, new <- keepGt (n - 1) dom]
expand (All, ins) domains = merge $ sort [uneval ins dom | dom <- domains]

main = getContents >>= print . answer . lines

answer ls = sum $ size <$> foldl (flip expand) [(2026, 2026)] ins
  where
    ins :: [(Cond, Rule)]
    ins = reverse $ either (error . show) id <$> parse instruction "" <$> ls
    size (lo, hi) = hi - lo + 1
