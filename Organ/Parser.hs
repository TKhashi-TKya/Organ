module Parser (parse) where

import Data.List (find, isPrefixOf)
import IRBuilder

tokenPatterns :: [(String, IRBuilder ())]
tokenPatterns =
    [ ("S", start)
    , ("c1ccccc1", end)
    , ("(=O)", output)
    , ("(I)", input)
    , ("(O)", move 1)
    , ("(N)", move (-1))
    , ("=", add 1)
    , ("#", add (-1))
    , ("O", startWhile)
    , ("N", endWhile)
    ]

matchToken :: String -> Maybe (IRBuilder (), Int)
matchToken smiles =
    find (\(pattern, _) -> pattern `isPrefixOf` smiles) tokenPatterns >>= \(pattern, action) ->
    pure (action, length pattern)

parse :: String -> IRBuilder ()
parse [] = pure ()
parse smiles =
    case matchToken smiles of
        Just (action, n) ->
            action >> parse (drop n smiles)
        Nothing ->
            parse (tail smiles)
