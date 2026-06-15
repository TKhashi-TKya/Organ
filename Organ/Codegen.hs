module Codegen 
( Codegen
, start
, halt
, input
, output
, move
, add
, whileStart
, whileEnd
, runCodegen
) where

import Control.Monad.State

data CodegenState = CodegenState
    { idx       :: Int
    , loopId    :: Int
    , loopStack :: [Int]
    , body   :: [String]
    }

initialState :: CodegenState
initialState = CodegenState
    { idx = 1
    , loopId = 0
    , loopStack = []
    , body = []
    }

type Codegen = State CodegenState

emit :: String -> Codegen ()
emit s = modify (\st -> st { body = body st ++ [s] })

getIdx :: Codegen Int
getIdx = gets idx

addIdx :: Int -> Codegen ()
addIdx n = modify (\st -> st { idx = idx st + n })

newLoop :: Codegen Int
newLoop = do
    i <- gets loopId
    modify (\s -> s { loopId = i + 1 })
    pure i

pushLoop :: Int -> Codegen ()
pushLoop n =
    modify (\st -> st { loopStack = n : loopStack st })

popLoop :: Codegen Int
popLoop = do
    st <- get
    case loopStack st of
        [] -> error "unmatched ]"
        (x:xs) -> do
            put st { loopStack = xs }
            pure x

start :: Codegen ()
start = do
    emit "define i32 @main() {"
    emit "  %data = alloca i8*, align 8"
    emit "  %ptr = alloca i8*, align 8"
    emit "  %data_ptr = call i8* @calloc(i64 30000, i64 1)"
    emit "  store i8* %data_ptr, i8** %data, align 8"
    emit "  store i8* %data_ptr, i8** %ptr, align 8"

halt :: Codegen ()
halt = do
    i <- getIdx

    emit $ "  %" ++ show i ++ " = load i8*, i8** %data, align 8"
    emit $ "  call void @free(i8* %" ++ show i ++ ")"
    emit "  ret i32 0"
    emit "}"
    emit ""
    emit "declare i8* @calloc(i64, i64)"
    emit ""
    emit "declare void @free(i8*)"
    emit ""
    emit "declare i32 @putchar(i32)"
    emit ""
    emit "declare i32 @getchar()"

input :: Codegen ()
input = do
    i <- getIdx

    emit $ "  %" ++ show i ++ " = call i32 @getchar()"
    emit $ "  %" ++ show (i + 1) ++ " = trunc i32 %" ++ show i ++ " to i8"
    emit $ "  %" ++ show (i + 2) ++ " = load i8*, i8** %ptr, align 8"
    emit $ "  store i8 %" ++ show (i + 1) ++ ", i8* %" ++ show (i + 2) ++ ", align 1"

    addIdx 3

output :: Codegen ()
output = do
    i <- getIdx

    emit $ "  %" ++ show i ++ " = load i8*, i8** %ptr, align 8"
    emit $ "  %" ++ show (i + 1) ++ " = load i8, i8* %" ++ show i ++ ", align 1"
    emit $ "  %" ++ show (i + 2) ++ " = sext i8 %" ++ show (i + 1) ++ " to i32"
    emit $ "  %" ++ show (i + 3) ++ " = call i32 @putchar(i32 %" ++ show (i + 2) ++ ")"

    addIdx 4

move :: Int -> Codegen ()
move diff = do
    i <- getIdx

    emit $ "  %" ++ show i ++ " = load i8*, i8** %ptr, align 8"
    emit $ "  %" ++ show (i + 1) ++ " = getelementptr inbounds i8, i8* %" ++ show i ++ ", i32 " ++ show diff
    emit $ "  store i8* %" ++ show (i + 1) ++ ", i8** %ptr, align 8"

    addIdx 2

add :: Int -> Codegen ()
add diff = do
    i <- getIdx

    emit $ "  %" ++ show i ++ " = load i8*, i8** %ptr, align 8"
    emit $ "  %" ++ show (i + 1) ++ " = load i8, i8* %" ++ show i ++ ", align 1"
    emit $ "  %" ++ show (i + 2) ++ " = add i8 %" ++ show (i + 1) ++ ", " ++ show diff
    emit $ "  store i8 %" ++ show (i + 2) ++ ", i8* %" ++ show i ++ ", align 1"

    addIdx 3

whileStart :: Codegen ()
whileStart = do
    n <- newLoop
    i <- getIdx

    pushLoop n
    emit $ "  br label %while_cond" ++ show n
    emit $ "while_cond" ++ show n ++ ":"
    emit $ "  %" ++ show i ++ " = load i8*, i8** %ptr, align 8"
    emit $ "  %" ++ show (i + 1) ++ " = load i8, i8* %" ++ show i ++ ", align 1"
    emit $ "  %" ++ show (i + 2) ++ " = icmp ne i8 %" ++ show (i + 1) ++ ", 0"
    emit $ "  br i1 %" ++ show (i + 2) ++ ", label %while_body" ++ show n ++ ", label %while_end" ++ show n
    emit $ "while_body" ++ show n ++ ":"

    addIdx 3

whileEnd :: Codegen ()
whileEnd = do
    n <- popLoop

    emit $ "  br label %while_cond" ++ show n
    emit $ "while_end" ++ show n ++ ":"

runCodegen :: Codegen () -> String
runCodegen m = unlines . body $ execState m initialState