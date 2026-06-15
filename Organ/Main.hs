import System.Process (readProcess, callCommand)
import System.FilePath (dropExtension)
import Lexer (consume)
import Parser (parser)
import Codegen (runCodegen)
import Distribution.Simple.Utils (dropExeExtension)

main :: IO ()
main = do
    input <- getLine
    let name = dropExeExtension input
    smiles <- readProcess "Python" ["mol2smiles.py", input] ""
    let tokens = consume smiles
    let ir = parser tokens
    let llvmIR = runCodegen ir
    writeFile (name ++ ".ll") llvmIR
    callCommand $ "clang --target=x86_64-pc-windows-msvc " ++ name ++ ".ll -o " ++ name ++ ".exe"