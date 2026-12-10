module Main where

import Control.Monad.ST (ST)
import qualified Data.Text as T
import qualified Data.Text.Array as TA
import qualified Data.Text.Foreign as TF
import qualified Data.Text.Internal as TI
import qualified Data.Text.Unsafe as TU

-- A name and a number in one new array, as AIHC's lowering numbers names.
numbered :: T.Text -> Int -> T.Text
numbered (TI.Text array offset len) number = TI.Text (TA.run fill) 0 size
  where
    digits = length (show number)
    size = len + 1 + digits
    fill :: ST s (TA.MArray s)
    fill = do
      target <- TA.new size
      TA.copyI len target 0 array offset
      TA.unsafeWrite target len 95
      mapM_ (\(i, c) -> TA.unsafeWrite target (len + 1 + i) (fromIntegral (fromEnum c))) (zip [0 ..] (show number))
      pure target

samples :: [T.Text]
samples = map T.pack ["", "a", "hello world", "héllo", "naïve café", "日本語 text", "a\128512b", "\955x.x", "tab\tnew\nline"]

-- Every character with its byte offset and width, walking as a lexer does.
walk :: T.Text -> [(Int, Char, Int)]
walk text = go 0
  where
    end = TU.lengthWord8 text
    go i
      | i >= end = []
      | otherwise =
          let TU.Iter c d = TU.iter text i
           in (i, c, d) : go (i + d)

main :: IO ()
main = do
  mapM_ (print . TU.lengthWord8) samples
  mapM_ (print . walk) samples
  mapM_ (\t -> print [T.unpack (TU.takeWord8 i t) | (i, _, _) <- walk t]) samples
  mapM_ (\t -> print [T.unpack (TU.dropWord8 i t) | (i, _, _) <- walk t]) samples
  mapM_ (\t -> print (TU.takeWord8 (TU.lengthWord8 t) t == t, T.null (TU.dropWord8 (TU.lengthWord8 t) t))) samples
  print (TU.lengthWord8 (T.takeWhile (/= ' ') (T.pack "日本語 text")))
  print (map TF.lengthWord8 samples)
  print [numbered t n | (t, n) <- zip samples [0, 7, 42, 1234]]
  print (numbered (T.drop 2 (T.pack "xxnaïve")) 9)
