module Main where

import Data.Function (on)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Data.List.Extra (minimumBy)
import Data.Sequence (Seq (..))
import Data.Sequence qualified as Seq
import Text.Megaparsec
import Text.Megaparsec.Char
import Utils
import Prelude hiding (id)

type Graph = IntMap [Int]

---

main :: IO ()
main =
    run
        Config
            { parser =
                IM.fromListWith (++) . concat
                    <$> sepEndBy entry newline
            , run1 = putShowLn . center
            , run2 = putShowLn . trilaterate 2026
            }
  where
    entry = do
        x <- integer <* char '-'
        ys <- sepBy integer (char ',')
        return $ concatMap (\y -> [(x, [y]), (y, [x])]) ys

    eccentricity :: Graph -> Int -> Int
    eccentricity g start = bfs (IS.singleton start) (Seq.singleton (start, 0)) 0
      where
        bfs _ Empty maxD = maxD
        bfs visited ((u, d) :<| queue) maxD =
            let neighbors = filter (`IS.notMember` visited) (IM.findWithDefault [] u g)
                visited' = foldr IS.insert visited neighbors
                queue' = queue <> Seq.fromList [(v, d + 1) | v <- neighbors]
             in bfs visited' queue' (max maxD d)

    center :: Graph -> [Int]
    center g = IM.keys $ IM.filter (== r) es
      where
        es = IM.mapWithKey (\v _ -> eccentricity g v) g
        r = minimum (IM.elems es)

    knownCoords =
        IM.fromList
            [ (1, (47, 30))
            , (2, (29, 59))
            , (3, (56, 35))
            , (511, (28, 34))
            ]

    knownPoints = IS.fromList [1, 2, 3, 511]

    distances x g = bfs (IS.singleton x) (Seq.singleton (x, 0)) IM.empty
      where
        bfs _ Empty ds = ds
        bfs visited ((u, d) :<| queue) ds
            | IM.keys ds == [1, 2, 3] = ds
            | otherwise =
                let
                    neighbors = filter (`IS.notMember` visited) (IM.findWithDefault [] u g)
                    visited' = foldr IS.insert visited neighbors
                    ds' = [(v, d + 1) | v <- neighbors]
                    knowns = IM.restrictKeys (IM.fromList ds') knownPoints
                    queue' = queue <> Seq.fromList ds'
                 in
                    bfs visited' queue' (IM.unionWith (+) ds knowns)

    trilaterate x g =
        let
            (ref, minD) = minimumBy (compare `on` snd) (IM.toList ds)
            Just ((refx, refy), others) = IM.pop ref knownCoords
            diamond =
                [ (refx + dx, y')
                | dx <- [-minD .. minD]
                , let dy = minD - abs dx
                , y' <- if dy == 0 then [refy] else [refy + dy, refy - dy]
                ]
         in
            filter (\p -> all (sieve p) (IM.toList others)) diamond
      where
        ds = distances x g
        sieve :: (Int, Int) -> (Int, (Int, Int)) -> Bool
        sieve (x', y') (id, (a, b)) =
            let
                d = ds IM.! id
             in
                abs (x' - a) + abs (y' - b) == d
