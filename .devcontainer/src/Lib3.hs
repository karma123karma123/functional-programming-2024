module Lib3
    ( stateTransition,
    StorageOp (..),
    storageOpLoop,
    parseCommand,
    parseStatements,
    marshallState,
    renderStatements,
    Statements(..),
    Command(..),
    renderQuery,
    executeQuery
    ) where

import qualified Lib2
import Data.List ( isPrefixOf, stripPrefix )
import qualified Data.Char as C
import Control.Concurrent.STM
    ( atomically,
      readTVar,
      readTVarIO,
      writeTVar,
      TVar,
      TVar,
      readTVar,
      writeTVar,
      atomically )
import Control.Concurrent.Chan
    ( newChan, readChan, writeChan, Chan )
import System.IO (withFile, IOMode(WriteMode),hPutStrLn,IOMode(ReadMode),hGetContents)
import Control.Exception (catch, SomeException)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Control.Monad.Trans.Except (ExceptT, throwE, runExceptT)
import Control.Monad.State (State, get, put, evalState)
import Control.Monad.IO.Class (liftIO)
import Control.Concurrent (newChan, writeChan, readChan)
import Control.Monad.Trans (lift)
import Control.Monad.State.Lazy (runState)


data StorageOp = Save String (Chan ()) | Load (Chan String)
-- | This function is started from main
-- in a dedicated thread. It must be used to control
-- file access in a synchronized manner: read requests
-- from chan, do the IO operations needed and respond
-- to a channel provided in a request.
-- Modify as needed.

storageOpLoop :: Chan StorageOp -> IO ()
storageOpLoop chan = do
    op <- readChan chan
    case op of
        Save content responseChan -> do
            let handleError :: SomeException -> IO ()
                handleError e = putStrLn $ "Error writing to file: " ++ show e
            catch (B.writeFile "state.txt" (BC.pack content)) handleError
            writeChan responseChan ()
            storageOpLoop chan

        Load responseChan -> do
            let handleError :: SomeException -> IO String
                handleError e = do
                    putStrLn $ "Error loading file: " ++ show e
                    return ""
            content <- catch (B.readFile "state.txt" >>= return . BC.unpack) handleError
            writeChan responseChan content
            storageOpLoop chan

data Statements = Batch [Lib2.Query] |
               Single Lib2.Query
               deriving (Show, Eq)

data Command = StatementCommand Statements |
               LoadCommand |
               SaveCommand
               deriving (Show, Eq)

-- | Parses user's input.
parseCommand :: String -> ExceptT String (State String) (Command, String)
parseCommand input = do
  let trimmedInput = dropWhile C.isSpace input
  case () of
    _ | "load" `isPrefixOf` trimmedInput -> do
          let remaining = drop (length "load") trimmedInput
          return (LoadCommand, remaining)
      | "save" `isPrefixOf` trimmedInput -> do
          let remaining = drop (length "save") trimmedInput
          return (SaveCommand, remaining)
      | otherwise -> do
        (query, rest) <- parseStatements trimmedInput
        return (StatementCommand query, rest)

-- | Parses Statement.
-- Must be used in parseCommand.
-- Reuse Lib2 as much as you can.
-- You can change Lib2.parseQuery signature if needed.
parseStatements :: String -> ExceptT String (State String) (Statements, String)
parseStatements input = do
  let trimmedInput = dropWhile (== ' ') input
  if "BEGIN" `isPrefixOf` trimmedInput then do
      case stripPrefix "BEGIN" trimmedInput of
        Just afterBegin -> do
          if null afterBegin then
            throwE "No commands found after BEGIN."
          else do
            commands <- parseBatchCommands afterBegin
            return (Batch commands, "")
        Nothing -> throwE "Expected 'BEGIN' to start batch processing."
  else do
    case runState (runExceptT (Lib2.parseQuery trimmedInput)) "" of 
      (Right query,_) -> return (Single query, "")
      (Left err, _) -> throwE ("No such command."++err)


parseBatchCommands :: String -> ExceptT String (State String) [Lib2.Query]
parseBatchCommands input = do
    let trimmedInput = dropWhile (== ' ') input
    if "END" `isPrefixOf` trimmedInput then
        return []
    else do
        parseNextQuery trimmedInput

parseNextQuery :: String -> ExceptT String (State String) [Lib2.Query]
parseNextQuery input = do
     let (statement, rest) = span (/= ';') input
     result <- Lib2.parseQuery (dropWhile C.isSpace statement)
     case result of
        query -> do
            let remainingRest = dropWhile C.isSpace (drop 1 rest)
            if null remainingRest then
                return [query]
            else do
                remainingQueries <- parseBatchCommands remainingRest
                return (query : remainingQueries)
        _ -> throwE ("Failed to parse command: " ++ statement)


-- | Converts program's state into Statements
-- (probably a batch, but might be a single query)
marshallState :: Lib2.State -> Statements
marshallState state =
    let albumQueries = concatMap albumToQueries (Lib2.albums state)
    in Batch albumQueries

albumToQueries :: Lib2.Album -> [Lib2.Query]
albumToQueries album =
    let createAlbumQuery = Lib2.CreateAlbum (Lib2.albumTitle album) (Lib2.artistName album) (Lib2.releaseYear album)
        songQueries = map (songToAddSongQuery (Lib2.albumTitle album)) (Lib2.songs album)
        subAlbumQueries = concatMap (subAlbumToQueries (Lib2.albumTitle album)) (Lib2.subAlbums album)
    in createAlbumQuery : songQueries ++ subAlbumQueries

songToAddSongQuery :: String -> Lib2.Song -> Lib2.Query
songToAddSongQuery = Lib2.AddSong

subAlbumToQueries :: String -> Lib2.Album -> [Lib2.Query]
subAlbumToQueries parentTitle subAlbum =
    let addSubAlbumQuery = Lib2.AddSubAlbum parentTitle (Lib2.albumTitle subAlbum) (Lib2.artistName subAlbum) (Lib2.releaseYear subAlbum)
        songQueries = map (songToAddSongQuery (Lib2.albumTitle subAlbum)) (Lib2.songs subAlbum)
        nestedSubAlbumQueries = concatMap (subAlbumToQueries (Lib2.albumTitle subAlbum)) (Lib2.subAlbums subAlbum)
    in addSubAlbumQuery : songQueries ++ nestedSubAlbumQueries


-- | Renders Statements into a String which
-- can be parsed back into Statements by parseStatements
-- function. The String returned by this function must be used
-- as persist program's state in a file. 
-- Must have a property test
-- for all s: parseStatements (renderStatements s) == Right(s, "")
renderStatements :: Statements -> String
renderStatements (Single query) = renderQuery query
renderStatements (Batch queries) = "BEGIN\n" ++ unlines (map renderQuery queries) ++ "END\n"

renderQuery :: Lib2.Query -> String
renderQuery (Lib2.AddSong albumName (Lib2.Song trackNumber songName (minutes, seconds))) =
    "add-song " ++ albumName ++ " " ++ show trackNumber ++ " " ++ songName ++ " " ++ show minutes ++ ":" ++ show seconds ++ ";"
renderQuery (Lib2.RemoveSong albumName songTitle) =
    "remove-song " ++ albumName ++ " " ++ songTitle ++ ";"
renderQuery (Lib2.UpdateSong albumName oldTitle (Lib2.Song trackNumber newName (minutes, seconds))) =
    "update-song " ++ albumName ++ " " ++ oldTitle ++ " "++ show trackNumber ++ " " ++ newName ++ " " ++ show minutes ++ ":" ++ show seconds ++ ";"
renderQuery (Lib2.CreateAlbum title artist year) =
    "create-album " ++ title ++ " " ++ artist ++ " " ++ show year ++ ";"
renderQuery (Lib2.DeleteAlbum albumName) =
    "delete-album " ++ albumName ++ ";"
renderQuery (Lib2.UpdateAlbum oldTitle newTitle artist year) =
    "update-album " ++ oldTitle ++ " " ++ newTitle ++ " " ++ artist ++ " " ++ show year ++ ";"
renderQuery (Lib2.AddSubAlbum parentTitle title artist year) =
    "add-sub-album " ++ parentTitle ++ " " ++ title ++ " " ++ artist ++ " " ++ show year ++ ";"
renderQuery (Lib2.RemoveSubAlbum parentTitle subAlbumTitle) =
    "remove-sub-album " ++ parentTitle ++ " " ++ subAlbumTitle ++ ";"
renderQuery (Lib2.UpdateSubAlbum parentTitle subAlbumTitle newTitle newArtist newYear) =
    "update-sub-album " ++ parentTitle ++ " " ++ subAlbumTitle ++ " " ++ newTitle ++ " " ++ newArtist ++ " " ++ show newYear ++ ";"
renderQuery (Lib2.CalculateDuration albumName) =
    "calculate-duration " ++ albumName ++ ";"
renderQuery Lib2.ListAlbums = "list-albums;"
renderQuery (Lib2.ListSubAlbums albumName) =
    "list-sub-albums " ++ albumName ++ ";"
renderQuery (Lib2.ListSongs albumName) =
    "list-songs " ++ albumName ++ ";"
renderQuery Lib2.Help = "help;"


-- | Updates a state according to a command.
-- Performs file IO via ioChan if needed.
-- This allows your program to share the state
-- between repl iterations, save the state to a file,
-- load the state from the file so the state is preserved
-- between program restarts.
-- Keep IO as small as possible.
-- State update must be executed atomically (STM).
-- Right contains an optional message to print, updated state
-- is stored in transactinal variable

stateTransition :: TVar Lib2.State -> Command -> Chan StorageOp -> IO (Either String (Maybe String))
stateTransition stateVar (StatementCommand statements) _ = do
    atomically $ do
        currentState <- readTVar stateVar
        let (messages, newState) = case statements of
                Batch queries -> foldl processBatchQuery ([], currentState) queries
                Single query ->
                    let result = executeQuery currentState query
                    in case result of
                        Right (msg, newState2) -> ([msg], newState2)
                        Left err -> ([err], currentState)
        writeTVar stateVar newState
        return $ Right (Just (unlines messages))
  where
    processBatchQuery (msgs, state) query =
        case executeQuery state query of
            Right (msg, newState) -> (msgs ++ [msg], newState)
            Left err -> (err : msgs, state)


stateTransition stateVar LoadCommand ioChan = do
    responseChan <- newChan
    writeChan ioChan (Load responseChan)
    content <- readChan responseChan
    case runState (runExceptT (parseStatements content)) "" of
        (Left err, _) -> return $ Left ("Failed to load state: " ++ err)
        (Right (statements, ""), _) -> do
               atomically $ do
                currentState <- readTVar stateVar
                let (_, newState) = case statements of
                        Batch queries -> foldl processBatchQuery ([], currentState) queries
                        Single query ->
                            let result = executeQuery currentState query
                            in case result of
                                Right (msg, newState2) -> ([msg], newState2)
                                Left err -> ([err], currentState)
                writeTVar stateVar newState
               return $ Right (Just "State loaded.")
        (Right (_, leftover), _) ->  do
            return $ Right ( Just ("Warning: leftover input after parsing: " ++ leftover))
        where
    processBatchQuery (msgs, state) query =
        case executeQuery state query of
            Right (msg, newState) -> (msgs ++ [msg], newState)
            Left err -> (err : msgs, state)

stateTransition stateVar SaveCommand ioChan = do
    currentState <- readTVarIO stateVar
    let content = renderStatements (marshallState currentState)
    responseChan <- newChan
    writeChan ioChan (Save content responseChan)
    _ <- readChan responseChan
    return $ Right (Just "State saved.")


executeQuery :: Lib2.State -> Lib2.Query -> Either String (String, Lib2.State)
executeQuery state query = case query of
    Lib2.AddSong albumName song ->
        case Lib2.addSong state albumName song of
            Right newState -> Right ("Song added.", newState)
            Left err -> Left err
    Lib2.RemoveSong albumName songTitle ->
        case Lib2.removeSong state albumName songTitle of
            Right newState -> Right ("Song removed.", newState)
            Left err -> Left err
    Lib2.UpdateSong albumName oldTitle newSong ->
        case Lib2.updateSong state albumName oldTitle newSong of
            Right newState -> Right ("Song updated.", newState)
            Left err -> Left err
    Lib2.CreateAlbum title artist year ->
        let newAlbum = Lib2.Album title artist year [] []
            updatedState = state { Lib2.albums = newAlbum : Lib2.albums state }
        in Right ("Album created.", updatedState)
    Lib2.DeleteAlbum albumName ->
        case Lib2.deleteAlbum state albumName of
            Right updatedState -> Right ("Album deleted.", updatedState)
            Left err -> Left err
    Lib2.UpdateAlbum oldTitle newTitle artist year ->
        let newAlbum = Lib2.Album newTitle artist year [] []
        in case Lib2.updateAlbum state oldTitle newAlbum of
             Right updatedState -> Right ( "Album updated.", updatedState)
             Left err -> Left err
    Lib2.AddSubAlbum parentTitle title artist year ->
        case Lib2.addSubAlbum state parentTitle title artist year of
            Right newState -> Right ("Sub-album added.", newState)
            Left err -> Left err
    Lib2.RemoveSubAlbum parentTitle subAlbumTitle ->
        case Lib2.removeSubAlbum state parentTitle subAlbumTitle of
            Right newState -> Right ( "Sub-album removed.", newState)
            Left err -> Left err
    Lib2.UpdateSubAlbum parentTitle subAlbumTitle newTitle newArtist newYear ->
        let updatedSubAlbum = Lib2.Album { Lib2.albumTitle = newTitle, Lib2.artistName = newArtist, Lib2.releaseYear = newYear, Lib2.songs = [], Lib2.subAlbums = [] }
            updatedAlbums = Lib2.updateSubAlbum (Lib2.albums state) parentTitle subAlbumTitle updatedSubAlbum
        in case updatedAlbums of
           [] -> Left ("Parent album with title '" ++ parentTitle ++ "' not found.")
           _  -> Right ( "Sub-album updated.", state { Lib2.albums = updatedAlbums })
    Lib2.CalculateDuration albumName ->
        case Lib2.calculateAlbumDuration state albumName of
            Right dur -> Right ( "Total duration: " ++ show dur ++ " seconds", state)
            Left err -> Left err
    Lib2.ListAlbums ->
        let albumList = map (\album -> Lib2.albumTitle album ++ " by " ++ Lib2.artistName album ++ " (" ++ show (Lib2.releaseYear album) ++ ")") (Lib2.albums state)
            output = if null albumList
                     then "No albums found."
                     else unlines albumList
        in Right ( output, state)
    Lib2.ListSubAlbums albumName ->
        case Lib2.findAlbum (Lib2.albums state) albumName of
            Just album ->
                let subAlbumList = map Lib2.albumTitle (Lib2.subAlbums album)
                    output = if null subAlbumList
                             then "No sub-albums found in this album."
                             else unlines subAlbumList
                in Right ( output, state)
            Nothing -> Left "Album not found."
    Lib2.ListSongs albumName ->
        case Lib2.findAlbum (Lib2.albums state) albumName of
            Just album ->
                let songList = map (\song -> show (Lib2.trackNumber song) ++ ": " ++ Lib2.songTitle song) (Lib2.songs album)
                    output = if null songList
                             then "No songs found in this album."
                             else unlines songList
                in Right ( output, state)
            Nothing -> Left "Album not found."
    Lib2.Help -> Right ( Lib2.helpMessage, state)

