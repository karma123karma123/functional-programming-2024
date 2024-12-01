{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Redundant return" #-}
module Main (main) where

import Control.Monad.IO.Class (liftIO)
import Data.String.Conversions (cs)
import Web.Scotty
import Data.Text.Lazy (pack)
import Control.Exception (IOException, try)
import Control.Concurrent.STM
import Control.Concurrent.MVar
import Control.Concurrent (newChan, writeChan, readChan)
import Control.Monad.Trans.Except (ExceptT, throwE, runExceptT)
import Control.Monad.State (State, get, put, evalState)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans (lift)
import Control.Monad.State.Lazy (runState)
import System.IO (withFile, IOMode(..), hPutStr, hGetContents)

import qualified Lib2
import qualified Lib3

main :: IO ()
main = do

    state <- newTVarIO Lib2.emptyState
    lock <- newMVar ()

    scotty 3000 $ do
        post "/" $ do
            command <- body
            liftIO $ putStrLn $ "Received command: " ++ cs command
            response <- liftIO $ handleRequest lock (cs command) state
            text $ pack response

handleRequest :: MVar () -> String -> TVar Lib2.State -> IO String
handleRequest lock command state = do
    case runState (runExceptT (Lib3.parseCommand command)) "" of
        (Left err, _) -> return $ "Error: " ++ err
        (Right (parsedCommand,""), _) -> do
            case parsedCommand of
                Lib3.SaveCommand -> do
                    currentState <- readTVarIO state
                    result <- saveState lock currentState
                    return $ either id fst result
                Lib3.LoadCommand -> do
                    result <- loadState lock
                    case result of
                        Left errMsg -> return errMsg
                        Right (msg, newState) -> do
                            atomically $ writeTVar state newState
                            return msg
                _ -> atomically $ do
                    currentState <- readTVar state
                    result <- handleCommand parsedCommand currentState
                    case result of
                        Left errMsg -> return $ "Error: " ++ errMsg
                        Right (newResponse, newState) -> do
                            writeTVar state newState
                            return newResponse

handleCommand :: Lib3.Command -> Lib2.State -> STM (Either String (String, Lib2.State))
handleCommand cmd currentState = case cmd of
  Lib3.StatementCommand statements -> do
    case statements of
        Lib3.Single query -> processSingleQuery query currentState
        Lib3.Batch queries -> processBatchQueries queries currentState
  Lib3.SaveCommand -> return $ Left "Error: SaveCommand should be handled elsewhere."
  Lib3.LoadCommand -> return $ Left "Error: LoadCommand should be handled elsewhere."

processSingleQuery :: Lib2.Query -> Lib2.State -> STM (Either String (String, Lib2.State))
processSingleQuery query currentState = do
  case Lib3.executeQuery currentState query of
    Left errMsg -> return $ Left ("Error: " ++ errMsg)
    Right (newResponse, newState) -> do
      return $ Right (newResponse, newState)


processBatchQueries :: [Lib2.Query] -> Lib2.State -> STM (Either String (String, Lib2.State))
processBatchQueries = go []
  where
    go :: [String] -> [Lib2.Query] -> Lib2.State -> STM (Either String (String, Lib2.State))
    go messages [] currentState' =
        return $ Right (unlines ("Batch execution completed:" : reverse messages), currentState')
    go messages (q:qs) currentState' =
        case Lib3.executeQuery currentState' q of
          Left errMsg ->
              return $ Left ("Error in batch: " ++ errMsg)
          Right (message, newState) ->
              go (message : messages) qs newState

writeFileStrict :: FilePath -> String -> IO (Either IOException ())
writeFileStrict filePath content = try $
    withFile filePath WriteMode $ \handle -> do
        hPutStr handle content

saveState :: MVar () -> Lib2.State -> IO (Either String (String, Lib2.State))
saveState lock currentState = do
    takeMVar lock
    let content = Lib3.renderStatements (Lib3.marshallState currentState)
    result <- writeFileStrict "state.txt" content
    putMVar lock ()
    case result of
        Left err -> return $ Left ("Failed to save state. Error: " ++ show err)
        Right _ -> return $ Right ("State saved successfully.", currentState)


readFileStrict :: FilePath -> IO (Either IOException String)
readFileStrict filePath = try $ 
    withFile filePath ReadMode $ \handle -> do
        contents <- hGetContents handle
        return $! contents 

loadState :: MVar () -> IO (Either String (String, Lib2.State))
loadState lock = do
    takeMVar lock
    result <- readFileStrict "state.txt"
    putMVar lock ()
    case result of
        Left _ -> return $ Left "Failed to load state: File not found or unreadable."
        Right content ->
            case runState (runExceptT (Lib3.parseStatements content)) "" of
            (Left err, _) -> return $ Left ("Error: " ++ err)
            (Right (statements, ""), _) ->
                let initialState = Lib2.emptyState
                    finalResult = processStatements initialState statements
                in case finalResult of
                    Left err -> return $ Left ("Error: " ++ err)
                    Right finalState -> return $ Right ("State loaded successfully.", finalState)

processStatements :: Lib2.State -> Lib3.Statements -> Either String Lib2.State
processStatements state (Lib3.Single query) =
    case Lib3.executeQuery state query of
        Left err -> Left err
        Right (_, newState) -> Right newState
processStatements state (Lib3.Batch queries) = foldl processQuery (Right state) queries
  where
    processQuery acc query = case acc of
        Left err -> Left err
        Right currentState -> case Lib3.executeQuery currentState query of
            Left err -> Left err
            Right (_, newState) -> Right newState