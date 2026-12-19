-- Forms of layout and declarations that hsc2hs uses.

infixr 5 :<

-- A constructor between two types, the right one applied.
data View a = Empty | a :< Maybe a

-- A record whose closing brace is in the first column.
data Config = Config {
    name :: String,
    size :: Int
}

-- Clauses on one line, separated by semicolons.
isSymbol :: Char -> Bool
isSymbol '!' = True; isSymbol '#' = True
isSymbol _ = False

-- An `in` in the column of the bindings of its let.
pairs :: String -> [(String, String)]
pairs text = let
    this = case break (== '=') text of
        (left, []) -> (left, "")
        (left, _ : right) -> (left, right)
    in [this]

-- A closing parenthesis in the column of the statements of the do block
-- that it is around.
both :: Int -> IO ()
both n = mapM_ (\m -> do
  print m
  print (m * 2)
  ) [n, n + 1]

describe :: View Int -> String
describe Empty = "empty"
describe (a :< b) = show a ++ " then " ++ show b

-- A case with alternatives on one line, in a list comprehension: the |
-- after the last alternative ends the case.
evens :: [Int] -> [String]
evens xs = [case x `mod` 2 of 0 -> "even"; _ -> "odd" | x <- xs]

-- Guards of a case alternative in the column of the statements of the do
-- block before them: the next guard ends that block.
classify :: Maybe Int -> IO ()
classify m = case m of
  Just n -> print n
  Nothing
    | null "" -> do
    putStrLn "empty"
    putStrLn "guard"
    | otherwise -> do
    putStrLn "other"

main :: IO ()
main = do
  putStrLn (describe (1 :< Just 2))
  putStrLn (describe Empty)
  let c = Config {name = "c", size = 3}
  putStrLn (name c ++ show (size c))
  print (map isSymbol "!#a")
  print (pairs "x=1")
  print (pairs "y")
  both 5
  print (evens [1, 2, 3])
  classify (Just 4)
  classify Nothing
