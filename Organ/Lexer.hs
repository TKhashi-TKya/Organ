module Lexer (consume) where

import Data.List (find, isPrefixOf)

patterns :: [(String, Char)]
patterns =
    [ ("S", 'S')
    , ("c1ccccc1", 'H')
    , ("(=O)",'O')
    , ("(I)",'I')
    , ("(O)",'R')
    , ("(N)",'L')
    , ("=",'P')
    , ("#",'M')
    , ("O",'[')
    , ("N",']')
    ]

matchAt :: String -> Maybe (Char, Int)
matchAt t =
    find (\(p, _) -> p `isPrefixOf` t) patterns >>= \(pat, sym) ->
    pure (sym, length pat)

consume :: String -> String
consume t
    | null t = []
    | otherwise =
        case matchAt t of
            Just (sym, n) -> sym : consume (drop n t)
            Nothing       -> consume (tail t)
