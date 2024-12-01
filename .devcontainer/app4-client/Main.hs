{-# LANGUAGE GADTs #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Monad.Free (Free(..), liftF)
import Control.Monad.Trans.State as S
import Control.Monad.Trans.Except
import Control.Monad.Trans.Class (lift)
import Data.String.Conversions (cs)
import Data.ByteString
import Network.Wreq
import Control.Lens
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as LBS
import Control.Monad (when)

-- DSL Definition for Command Program (Free Monad)

data CommandDSL next where
    SendCommand :: String -> (String -> next) -> CommandDSL next
    BatchCommands :: [String] -> ([String] -> next) -> CommandDSL next

instance Functor CommandDSL where
    fmap f (SendCommand cmd next) = SendCommand cmd (f . next)
    fmap f (BatchCommands cmds next) = BatchCommands cmds (f . next)

type CommandProgram = Free CommandDSL

-- DSL Operations (liftF to lift the commands into Free Monad)
sendCommand :: String -> CommandProgram String
sendCommand cmd = liftF $ SendCommand cmd id

batchCommands :: [String] -> CommandProgram ()
batchCommands cmds = liftF $ BatchCommands cmds (const ())


-- Interpreters: One-by-One, Batch, and In-memory (for testing)

-- Interpreter 1: Sends requests one-by-one to the server
interpretOneByOne :: CommandProgram a -> IO a
interpretOneByOne (Pure r) = return r
interpretOneByOne (Free (SendCommand cmd next)) = do
    let body = cs cmd :: ByteString
    resp <- post "http://localhost:3000" body
    putStrLn $ "Response: " ++ cs (resp ^. responseBody)
    interpretOneByOne (next (cs $ resp ^. responseBody))
interpretOneByOne (Free (BatchCommands cmds next)) = do
    results <- mapM (\cmd -> do
                         let body = cs cmd :: ByteString
                         resp <- post "http://localhost:3000" body
                         let result = cs $ resp ^. responseBody
                         putStrLn $ "Response: " ++ result 
                         return result) cmds
    interpretOneByOne (next results)

-- Interpreter 2: Tries to batch commands and minimize HTTP requests
interpretBatch :: CommandProgram a -> IO a
interpretBatch (Pure r) = return r
interpretBatch (Free (SendCommand cmd next)) = interpretBatchAcc [cmd] next
interpretBatch (Free (BatchCommands cmds next)) = do
    let batch = unlines cmds
    let body = cs batch :: ByteString
    resp <- post "http://localhost:3000" body
    putStrLn $ "Response: " ++ cs (resp ^. responseBody)
    interpretBatch (next [])

interpretBatchAcc :: [String] -> (String -> CommandProgram a) -> IO a
interpretBatchAcc cmds next = do
    if Prelude.length cmds >= 2 then do
        let batch = "BEGIN " ++ unwords (Prelude.map (++ ";") cmds) ++ " END"
        let body = cs batch :: ByteString
        resp <- post "http://localhost:3000" body
        let responseStr = cs (resp ^. responseBody)
        putStrLn $ "Batch Response: " ++ responseStr
        interpretBatch (next responseStr)
    else do
        putStrLn "Not enough commands to batch yet. Waiting for more..."
        case next "" of
            Pure r -> do
                when (not $ Prelude.null cmds) $ do
                    let batch = "BEGIN " ++ unwords (Prelude.map (++ ";") cmds) ++ " END"
                    let body = cs batch :: ByteString
                    resp <- post "http://localhost:3000" body
                    let responseStr = cs (resp ^. responseBody)
                    putStrLn $ "Final Batch Response: " ++ responseStr
                return r
            Free (SendCommand newCmd newNext) ->
                interpretBatchAcc (cmds ++ [newCmd]) newNext
            _ -> error "Unexpected case in CommandProgram"

-- Interpreter 3: In-memory state (for testing)
type MyState = [(String, String)]

interpretTest :: CommandProgram a -> MyState -> (a, MyState)
interpretTest (Pure r) state = (r, state)
interpretTest (Free (SendCommand cmd next)) state =
    let result = "Simulated result for: " ++ cmd
        newState = (cmd, result) : state
    in interpretTest (next result) newState
interpretTest (Free (BatchCommands cmds next)) state =
    let results = Prelude.map ("Simulated result for: " ++) cmds
        newState = Prelude.zip cmds results ++ state
    in interpretTest (next results) newState


main :: IO ()
main = do
    let program = do
            sendCommand "create-album MyAlbum Rock 2024"
            sendCommand "add-song MyAlbum 2 Song2 3:3"
            sendCommand "add-song MyAlbum 1 Song1 3:3"
            sendCommand "add-song MyAlbum 3 Song3 3:3"
            sendCommand "save"

        program2 = do
            sendCommand "create-album MyAlbumas Rock 2024"
            sendCommand "add-song MyAlbumas 2 Song2 3:3"
            sendCommand "add-song MyAlbumas 1 Song1 3:3"
            sendCommand "add-song MyAlbumas 3 Song3 3:3"

        program3 = do
            batchCommands ["BEGIN list-albums; calculate-duration MyAlbum END"]

    putStrLn "Running one-by-one interpreter:"
    _ <- interpretOneByOne program
    putStrLn "Done."

    putStrLn "\nRunning batch interpreter:"
    _ <- interpretBatch program2
    putStrLn "Done."

    putStrLn "Running one-by-one interpreter:"
    _ <- interpretOneByOne program3
    putStrLn "Done."

    putStrLn "\nRunning in-memory interpreter:"
    let (result, finalState) = interpretTest program []
    print result
    print finalState