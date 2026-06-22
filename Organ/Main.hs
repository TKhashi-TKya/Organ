import System.Process (readProcess, callCommand)
import System.FilePath (dropExtension)
import Parser (parse)
import IRBuilder (buildIR)
import Distribution.Simple.Utils (dropExeExtension)

main :: IO ()
main = do
    input <- getLine
    let name = dropExeExtension input
    smiles <- readProcess "Python" ["mol2smiles.py", input] ""
    let llvmIR = buildIR $ parse smiles
    writeFile (name ++ ".ll") llvmIR
    callCommand $ "clang --target=x86_64-pc-windows-msvc " ++ name ++ ".ll -o " ++ name ++ ".exe"