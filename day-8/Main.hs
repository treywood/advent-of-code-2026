module Main where

import Text.Megaparsec
import Text.Megaparsec.Char
import Utils

data Params = Params String Int Int

adjust n (Params seed start len) = Params seed (start + n) len

main :: IO ()
main =
    run
        Config
            { parser = params
            , run1 = putShowLn . generate
            , run2 = putShowLn . generate . adjust 100000000000000
            }
  where
    params :: Parser Params
    params = Params <$> seed <*> start <*> len
      where
        seed = string "Seed: " *> many alphaNumChar <* newline
        start = string "Password start: " *> integer <* newline
        len = string "Password length: " *> integer <* newline

    generate (Params seed start len) = map ((seed !!) . index) (take len [(start - 1) ..])
      where
        index i
            | i < length seed = i
            | otherwise =
                let
                    -- shift by seed length to start chunks at 0
                    pos = i - length seed
                    t = floor $ (sqrt (fromIntegral (8 * pos + 1)) - 1) / 2 -- triangle containing pos
                    c = t * (t + 1) `div` 2 -- index of the chunk
                    off = pos - c -- offset within chunk
                    pos' = 2 * t - off -- previous origin of this index
                 in
                    index pos'
