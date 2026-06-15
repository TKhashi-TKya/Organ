module Parser (parser) where

import Codegen

parser :: String -> Codegen ()
parser = mapM_ temp
    where
        temp c =
            case c of
                'S' -> start
                'H' -> halt
                'O' -> output
                'I' -> input
                'R' -> move 1
                'L' -> move (-1)
                'P' -> add 1
                'M' -> add (-1)
                '[' -> whileStart
                ']' -> whileEnd
