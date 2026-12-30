module Main where

import Utils

import Data.List (sort)
import Data.Map.Lazy qualified as M
import Text.Megaparsec
import Text.Megaparsec.Char
import Prelude hiding (id)

data Identifier
    = Point String
    | Shovel
    deriving (Show, Eq, Ord)

newtype Coord = Coord (Int, Int)
    deriving (Show, Eq, Ord)

instance Num Coord where
    (+) :: Coord -> Coord -> Coord
    Coord (x1, y1) + Coord (x2, y2) = Coord (x1 + x2, y1 + y2)

    (*) :: Coord -> Coord -> Coord
    Coord (x1, y1) * Coord (x2, y2) = Coord (x1 * x2, y1 * y2)

    abs :: Coord -> Coord
    abs (Coord (x, y)) = Coord (abs x, abs y)

    signum :: Coord -> Coord
    signum (Coord (x, y)) = Coord (signum x, signum y)

    fromInteger :: Integer -> Coord
    fromInteger x = Coord (fromInteger x, fromInteger x)

    negate :: Coord -> Coord
    negate (Coord (x, y)) = Coord (negate x, negate y)

half :: Coord -> Coord
half (Coord (x, y)) = Coord (x `div` 2, y `div` 2)

data Inst
    = At Identifier Coord
    | From Identifier Identifier Coord
    | Between Identifier Identifier Identifier
    deriving (Show, Eq, Ord)

data MidpointKey
    = Endpoints Identifier Identifier
    | MidAndEnd Identifier Identifier
    deriving (Eq, Ord, Show)

type Locations = M.Map Identifier Coord
type Parents = M.Map Identifier (Identifier, Coord)
type Midpoints = M.Map MidpointKey (Identifier, Coord, Coord, Coord)

data StepResult = Processed Bool | Skip Bool

main :: IO ()
main =
    run
        Config
            { parser = sepEndBy intruction newline
            , run1 = putShowLn . locate Shovel
            , run2 = putShowLn . locate (Point "X")
            }
  where
    intruction = parseAt <|> parseBetween <|> parseFrom
      where
        parseIdentifier :: Parser Identifier
        parseIdentifier =
            choice
                [ Shovel <$ string "SHOVEL"
                , Point <$> many alphaNumChar
                ]

        parseAt = try $ do
            id <- parseIdentifier
            string " is at "
            x <- integer
            char ','
            y <- integer
            return $ At id (Coord (x, y))

        parseFrom = try $ do
            id <- parseIdentifier
            string " is "
            x <- integer
            char ','
            y <- integer
            string " from "
            idFrom <- parseIdentifier
            return $ From id idFrom (Coord (x, y))

        parseBetween = try $ do
            id <- parseIdentifier
            string " is between "
            id1 <- parseIdentifier
            string " and "
            Between id id1 <$> parseIdentifier

    locate :: Identifier -> [Inst] -> Maybe Coord
    locate t xs = step M.empty M.empty M.empty False (sort xs) []
      where
        step :: Locations -> Parents -> Midpoints -> Bool -> [Inst] -> [Inst] -> Maybe Coord
        step known parents _ _ [] [] = lookup' t known parents
        step known parents _ False [] _ = lookup' t known parents
        step known parents _ True [] remaining = step known parents M.empty False remaining []
        step known parents midpoints changed (instruction : rest) remaining
            | member' t known parents = lookup' t known parents
            | otherwise = case result of
                Processed changed' -> step known' parents' midpoints' (changed || changed') rest remaining
                Skip changed' -> step known' parents' midpoints' (changed || changed') rest (instruction : remaining)
          where
            (result, known', parents', midpoints') = apply instruction known parents midpoints

        member' id known parents = M.member id known || M.member r known
          where
            (r, _) = find id parents

        lookup' id known parents = (+ off) <$> M.lookup r known
          where
            (r, off) = find id parents

        find :: Identifier -> Parents -> (Identifier, Coord)
        find id parents = find' id (id, 0)
          where
            find' idC (rP, offset) = case M.lookup idC parents of
                Just (idP, offP) -> find' idP (idP, offP + offset)
                Nothing -> (rP, offset)

        union a b delta known parents =
            if rA == rB
                then (False, known, parents)
                else
                    let
                        offset = offB + delta - offA
                        parents' = M.insert rA (rB, offset) parents
                        known' = case (M.lookup rA known, M.lookup rB known) of
                            (Just p, Nothing) -> M.insert rB (p - offset) known
                            _ -> known
                     in
                        (True, known', parents')
          where
            (rA, offA) = find a parents
            (rB, offB) = find b parents

        merge key targetRoot oT o1 o2 known parents midpoints =
            case M.lookup key midpoints of
                Nothing ->
                    let
                        midpoints' = M.insert key (targetRoot, oT, o1, o2) midpoints
                     in
                        (False, known, parents, midpoints')
                Just (targetRoot', oT', o1', o2') ->
                    let
                        delta = calcDelta key (oT, o1, o2) (oT', o1', o2')
                        (changed, known', parents') = union targetRoot targetRoot' delta known parents
                     in
                        (changed, known', parents', midpoints)
          where
            calcDelta (Endpoints _ _) (oM, o1, o2) (oM', o1', o2') = half (o1 - o1' + (o2 - o2')) + oM' - oM
            calcDelta (MidAndEnd _ _) (oB, oM, oA) (oB', oM', oA') = 2 * (oM - oM') - (oA - oA') + oB' - oB

        apply :: Inst -> Locations -> Parents -> Midpoints -> (StepResult, Locations, Parents, Midpoints)
        apply (At id c) known parents midpoints = (Processed True, known', parents, midpoints)
          where
            known' = M.insert id c known
        apply (From id1 id2 delta) known parents midpoints = (Processed changed, known', parents', midpoints)
          where
            (changed, known', parents') = union id1 id2 delta known parents
        apply (Between m a b) known parents midpoints = case (M.lookup rM known, M.lookup rA known, M.lookup rB known) of
            (Just _, Just _, Just _) -> (Processed False, known, parents, midpoints)
            (Nothing, Just pA, Just pB) ->
                let
                    cA = pA + offA
                    cB = pB + offB
                    cM = half (cA + cB)
                    pM = cM - offM
                    known' = M.insert rM pM known
                 in
                    (Processed True, known', parents, midpoints)
            (Just pM, Nothing, Just pB) ->
                let
                    cM = pM + offM
                    cB = pB + offB
                    cA = cM + cM - cB
                    pA = cA - offA
                    known' = M.insert rA pA known
                 in
                    (Processed True, known', parents, midpoints)
            (Just pM, Just pA, Nothing) ->
                let
                    cM = pM + offM
                    cA = pA + offA
                    cB = cM + cM - cA
                    pB = cB - offB
                    known' = M.insert rB pB known
                 in
                    (Processed True, known', parents, midpoints)
            _ ->
                let
                    (keyEnd, o1, o2) =
                        if rA <= rB
                            then ((rA, rB), offA, offB)
                            else ((rB, rA), offB, offA)

                    (c1, k1, p1, m1) = merge (uncurry Endpoints keyEnd) rM offM o1 o2 known parents midpoints
                    (c2, k2, p2, m2) = merge (MidAndEnd rM rA) rB offB offM offA k1 p1 m1
                    (c3, k3, p3, m3) = merge (MidAndEnd rM rB) rA offA offM offB k2 p2 m2
                 in
                    (Skip (c1 || c2 || c3), k3, p3, m3)
          where
            (rM, offM) = find m parents
            (rA, offA) = find a parents
            (rB, offB) = find b parents
