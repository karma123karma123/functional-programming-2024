{-# LANGUAGE InstanceSigs #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use <|>" #-}

module Lib2
    ( Query(..),
    parseQuery,
    Lib2.State(..),
    emptyState,
    stateTransition,
    Song(..),
    Album(..),
    deleteAlbum,
    updateAlbum,
    addSong,
    removeSong,
    updateSong,
    addSubAlbum,
    removeSubAlbum,
    updateSubAlbum,
    calculateAlbumDuration,
    findAlbum,
    helpMessage
    ) where


import qualified Data.Char as C
import qualified Data.List as L
import Data.Ord (comparing)
import Control.Monad.State as S (State, get, put, evalState)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans (lift)
import Control.Monad.State.Lazy (runState)
import Data.List (isPrefixOf)
import Control.Monad.State (modify)
import Control.Monad.Trans.Except (ExceptT(..),throwE, runExceptT, catchE)


data Song = Song
  { trackNumber :: Int
  , songTitle   :: String
  , duration    :: (Int, Int)  -- (minutes, seconds)
  } deriving (Eq, Show)

data Album = Album
  { albumTitle  :: String
  , artistName  :: String
  , releaseYear :: Int
  , songs       :: [Song]
  , subAlbums   :: [Album]
  } deriving (Eq, Show)


data State = State { albums :: [Album] }
  deriving (Eq, Show)

emptyState :: Lib2.State
emptyState = State { albums = [] }


data Query
  = CreateAlbum String String Int
  | ListAlbums
  | DeleteAlbum String
  | UpdateAlbum String String String Int
  | CalculateDuration String
  | AddSong String Song
  | RemoveSong String String
  | UpdateSong String String Song
  | AddSubAlbum String String String Int
  | RemoveSubAlbum String String
  | UpdateSubAlbum String String String String Int
  | ListSongs String
  | ListSubAlbums String
  | Help
  deriving (Eq, Show)

type Parser a = ExceptT String (S.State String) a

integerParser :: Parser Int
integerParser = do
  input <- lift get
  let (digits, rest) = span C.isDigit input
  if null digits
    then throwE"Expected an integer but found none"
    else do
      lift (put rest)
      return (read digits)

whitespaceParser :: Parser ()
whitespaceParser = do
  input <- lift get
  let (spaces, rest) = span (== ' ') input
  if null spaces
    then throwE"Expected whitespace"
    else lift (put rest)

wordParser :: Parser String
wordParser = do
  input <- lift get
  let (word, rest) = span (/= ' ') input
  if null word
    then throwE"Expected a word but found none"
    else do
      lift (put rest)
      return word
      
expect :: String -> Parser ()
expect expected = do
  input <- lift get
  if expected `isPrefixOf` input
    then lift (modify (drop (length expected)))
    else throwE$ "Expected '" ++ expected ++ "' but found '" ++ take (length expected) input ++ "'"

orElse'' :: ExceptT String (S.State String) (Int, Int) -> ExceptT String (S.State String) (Int, Int) -> ExceptT String (S.State String) (Int, Int)
orElse'' p1 p2 = ExceptT $ do
  result <- runExceptT p1
  case result of
    Left _  -> runExceptT p2
    Right x -> return (Right x)

orElse :: Parser Query -> Parser Query -> Parser Query
orElse first second = first `catchE` (\_ -> second)

parseQuery :: String -> Parser Query
parseQuery input =
  parserToEither createAlbumParser 
  `orElse` parserToEither listAlbumsParser 
  `orElse` parserToEither deleteAlbumParser 
  `orElse` parserToEither updateAlbumParser 
  `orElse` parserToEither calculateDurationParser 
  `orElse` parserToEither addSongParser 
  `orElse` parserToEither removeSongParser 
  `orElse` parserToEither updateSongParser 
  `orElse` parserToEither addSubAlbumParser 
  `orElse` parserToEither removeSubAlbumParser 
  `orElse` parserToEither updateSubAlbumParser 
  `orElse` parserToEither listSongsParser 
  `orElse` parserToEither listSubAlbumsParser 
  `orElse` parserToEither helpParser
  `orElse` errorParser
  where
    parserToEither :: Parser Query -> ExceptT String (S.State String) Query
    parserToEither parser = do
      case runState (runExceptT parser) input of
        (Left err, _)  -> throwE err
        (Right result, _) -> return result 


createAlbumParser :: Parser Query
createAlbumParser = do
  expect "create-album"
  whitespaceParser
  albumName <- wordParser
  whitespaceParser
  artist <- wordParser
  whitespaceParser
  year <- integerParser
  return $ CreateAlbum albumName artist year

listAlbumsParser :: Parser Query
listAlbumsParser = do
  expect "list-albums"
  return ListAlbums

deleteAlbumParser :: Parser Query
deleteAlbumParser = do
  expect "delete-album"
  whitespaceParser
  albumName <- wordParser
  return $ DeleteAlbum albumName

updateAlbumParser :: Parser Query
updateAlbumParser = do
  expect "update-album"
  whitespaceParser
  oldAlbumName <- wordParser
  whitespaceParser
  newAlbumName <- wordParser
  whitespaceParser
  newArtist <- wordParser
  whitespaceParser
  newYear <- integerParser
  return $ UpdateAlbum oldAlbumName newAlbumName newArtist newYear

calculateDurationParser :: Parser Query
calculateDurationParser = do
  expect "calculate-duration"
  whitespaceParser
  albumName <- wordParser
  return $ CalculateDuration albumName

addSongParser :: Parser Query
addSongParser = do
  expect "add-song"
  whitespaceParser
  albumName <- wordParser
  whitespaceParser
  trackNumber <- integerParser
  whitespaceParser
  songTitle <- wordParser
  whitespaceParser
  duration <- parseDurationWithColon `orElse''` parseDurationWithoutColon
  return $ AddSong albumName (Song trackNumber songTitle duration)

removeSongParser :: Parser Query
removeSongParser = do
  expect "remove-song"
  whitespaceParser
  albumName <- wordParser
  whitespaceParser
  songT <- wordParser
  return $ RemoveSong albumName songT

updateSongParser :: Parser Query
updateSongParser = do
    expect "update-song"
    _ <- whitespaceParser
    albumName <- wordParser
    _ <- whitespaceParser
    songT <- wordParser
    _ <- whitespaceParser
    tnInteger <- integerParser
    let tn = fromIntegral tnInteger
    _ <- whitespaceParser
    newSongTitle <- wordParser
    _ <- whitespaceParser
    dur <- (parseDurationWithColon `orElse''` parseDurationWithoutColon)
    return $ UpdateSong albumName songT (Song tn newSongTitle dur)


addSubAlbumParser :: Parser Query
addSubAlbumParser = do
    expect "add-sub-album"
    _ <- whitespaceParser
    albumName <- wordParser
    _ <- whitespaceParser
    subAlbumName <- wordParser
    _ <- whitespaceParser
    artist <- wordParser
    _ <- whitespaceParser
    yearInteger <- integerParser
    let year = fromIntegral yearInteger
    return $ AddSubAlbum albumName subAlbumName artist year

removeSubAlbumParser :: Parser Query
removeSubAlbumParser = do
    expect"remove-sub-album"
    _ <- whitespaceParser
    albumName <- wordParser
    _ <- whitespaceParser
    subAlbumName <- wordParser
    return $ RemoveSubAlbum albumName subAlbumName

updateSubAlbumParser :: Parser Query
updateSubAlbumParser = do
   expect"update-sub-album"
   _ <- whitespaceParser
   albumName <- wordParser
   _ <- whitespaceParser
   subAlbumName <- wordParser
   _ <- whitespaceParser
   newSubAlbumName <- wordParser
   _ <- whitespaceParser
   artist <- wordParser
   _ <- whitespaceParser
   newYearInteger <- integerParser
   let newYear = fromIntegral newYearInteger
   return $ UpdateSubAlbum albumName subAlbumName newSubAlbumName artist newYear

listSongsParser :: Parser Query
listSongsParser = do
    expect "list-songs"
    _ <- whitespaceParser
    albumName <- wordParser
    return $ ListSongs albumName

listSubAlbumsParser :: Parser Query
listSubAlbumsParser = do
    expect "list-sub-albums"
    _ <- whitespaceParser
    albumName <- wordParser
    return $ ListSubAlbums albumName

helpParser :: Parser Query
helpParser = do
    expect "help"
    return Help

errorParser :: Parser Query
errorParser = throwE "Invalid query"


-- Parses duration in the format "minutes:seconds"
parseDurationWithColon :: Parser (Int, Int)
parseDurationWithColon = do
  input <- lift S.get
  let (minutesStr, rest1) = break (== ':') input
      (secondsStr, rest2) = break (== ' ') (drop 1 rest1)
  case (reads minutesStr, reads secondsStr) of
    ([(minutes, "")], [(seconds, "")]) -> do
      lift $ S.put (dropWhile (== ' ') rest2)
      return (minutes, seconds)
    _ -> throwE"Invalid duration format (expected minutes:seconds)"

-- Parses duration in the format "minutes seconds"
parseDurationWithoutColon :: Parser (Int, Int)
parseDurationWithoutColon = do
  input <- lift S.get
  let (minutesStr, rest1) = span C.isDigit input
      (secondsStr, rest2) = span C.isDigit (dropWhile (== ' ') rest1)
  case (reads minutesStr, reads secondsStr) of
    ([(minutes, "")], [(seconds, "")]) -> do
      lift $ S.put (dropWhile (== ' ') rest2)
      return (minutes, seconds)
    _ -> throwE"Invalid duration format (expected minutes seconds)"



-- For finding and updating albums and sub-albums --------------------------------------------------------------------

findAlbum :: [Album] -> String -> Maybe Album
findAlbum albumList albumName = foldr tryFind Nothing albumList
  where
    tryFind album acc =
      maybe acc Just (findAlbumInAlbum albumName album)

findAlbumInAlbum :: String -> Album -> Maybe Album
findAlbumInAlbum albumName album
    | albumTitle album == albumName = Just album
    | otherwise = findInSubAlbums (subAlbums album)
  where
    findInSubAlbums [] = Nothing
    findInSubAlbums (subAlbum:rest) =
      case findAlbumInAlbum albumName subAlbum of
        Just foundAlbum -> Just foundAlbum
        Nothing         -> findInSubAlbums rest


updateAlbum :: Lib2.State -> String -> Album -> Either String Lib2.State
updateAlbum state albumName updatedAlbum =
  case updateAlbums of
    [] -> Left ("Album with name " ++ albumName ++ " not found.")
    updated -> Right state { albums = updated }
  where
    updateAlbums = updateAlbumInState (albums state) albumName updatedAlbum

updateAlbumInState :: [Album] -> String -> Album -> [Album]
updateAlbumInState albumList albumName updatedAlbum =
    map updateAlbumInList albumList
  where
    updateAlbumInList album
      | albumTitle album == albumName = updatedAlbum
      | otherwise = album { subAlbums = updateAlbumInState (subAlbums album) albumName updatedAlbum }

updateSubAlbum :: [Album] -> String -> String -> Album -> [Album]
updateSubAlbum albumList parentTitle subAlbumTitle newSubAlbum =
    map updateSubAlbumInList albumList
  where
    updateSubAlbumInList alb
      | albumTitle alb == parentTitle = alb { subAlbums = updateAlbumInState (subAlbums alb) subAlbumTitle newSubAlbum }
      | otherwise = alb

-- -----------------------------------------------------------------------------------------------------------------------------

-- Songs --------------------------------------------------------------------------------------------------

addSong :: Lib2.State -> String -> Song -> Either String Lib2.State
addSong state albumName newSong =
  case findAlbum (albums state) albumName of
    Just album ->
      let updatedAlbum = album { songs = newSong : songs album }
          updatedAlbums = updateAlbumInState (albums state) albumName updatedAlbum
      in Right $ state { albums = updatedAlbums }
    Nothing -> Left "Album not found."

removeSong :: Lib2.State -> String -> String -> Either String Lib2.State
removeSong st albumName songTitleToRemove =
  case findAlbum (albums st) albumName of
    Just album ->
      let updatedSongs = filter (\song -> songTitle song /= songTitleToRemove) (songs album)
          updatedAlbum = album { songs = updatedSongs }
          updatedAlbums = updateAlbumInState (albums st) albumName updatedAlbum
      in Right $ st { albums = updatedAlbums }
    Nothing -> Left "Album not found."


updateSong :: Lib2.State -> String -> String -> Song -> Either String Lib2.State
updateSong state albumName oldSongTitle newSong =
  case findAlbum (albums state) albumName of
    Just album ->
      let updatedSongs = map (\song -> if songTitle song == oldSongTitle then newSong else song) (songs album)
          updatedAlbum = album { songs = updatedSongs }
          updatedAlbums = updateAlbumInState (albums state) albumName updatedAlbum
      in Right $ state { albums = updatedAlbums }
    Nothing -> Left "Album not found."

-- -----------------------------------------------------------------------------------------------------

-- Duration calculation ----------------------------------------------------------------------------------
calculateAlbumDuration :: Lib2.State -> String -> Either String Int
calculateAlbumDuration st albumName =
   case findAlbum (albums st) albumName of
    Just album -> Right $ totalDuration album
    Nothing    -> Left "Album not found."

totalDuration :: Album -> Int
totalDuration album =
  sum (map songToSeconds (songs album)) + sum (map totalDuration (subAlbums album))

songToSeconds :: Song -> Int
songToSeconds (Song _ _ (minutes, seconds)) = minutes * 60 + seconds

-- ---------------------------------------------------------------------------------------------------------

-- Albums ----------------------------------------------------------------------------------------------------

deleteAlbum :: Lib2.State -> String -> Either String Lib2.State
deleteAlbum st albumName =
  let existingAlbums = albums st
  in if any (\album -> albumTitle album == albumName) existingAlbums
     then let updatedAlbums = filter ((/= albumName) . albumTitle) existingAlbums
          in Right $ st { albums = updatedAlbums }
     else Left "Album not found"

addSubAlbum :: Lib2.State -> String -> String -> String -> Int -> Either String Lib2.State
addSubAlbum state parentTitle title artist year =
  case findAlbum (albums state) parentTitle of
    Just parentAlbum ->
      let newSubAlbum = Album title artist year [] []
          updatedParent = parentAlbum { subAlbums = newSubAlbum : subAlbums parentAlbum }
          updatedAlbums = updateAlbumInState (albums state) parentTitle updatedParent
      in Right $ state { albums = updatedAlbums }
    Nothing -> Left "Parent album not found."

removeSubAlbum :: Lib2.State -> String -> String -> Either String Lib2.State
removeSubAlbum st parentTitle subAlbumTitle =
  case findAlbum (albums st) parentTitle of
    Just parentAlbum ->
      let updatedSubAlbums = filter ((/= subAlbumTitle) . albumTitle) (subAlbums parentAlbum)
          updatedParent = parentAlbum { subAlbums = updatedSubAlbums }
          updatedAlbums = updateAlbumInState (albums st) parentTitle updatedParent
      in Right $ st { albums = updatedAlbums }
    Nothing -> Left "Parent album not found."

-- --------------------------------------------------------------------------------------------------------------

-- For songs -------------------------------------------------------------------------------------------------------

stateTransition :: Lib2.State -> Query -> Either String (Maybe String, Lib2.State)
stateTransition state query = 
  case query of
    AddSong albumName song -> 
      case addSong state albumName song of
        Left err -> Left err
        Right newState -> Right (Just "Song added.", newState)
    
    RemoveSong albumName songT -> 
      case removeSong state albumName songT of
        Left err -> Left err
        Right newState -> Right (Just "Song removed.", newState)

    UpdateSong albumName oldTitle newSong ->
      case updateSong state albumName oldTitle newSong of
        Left err -> Left err
        Right newState -> Right (Just "Song updated.", newState)

-- --------------------------------------------------------------------------------------------------------------

-- For albums -------------------------------------------------------------------------------------------------------

    CreateAlbum title artist year ->
      let newAlbum = Album title artist year [] []
          updatedState = state { albums = newAlbum : albums state }
      in Right (Just "Album created.", updatedState)

    DeleteAlbum albumName ->
      case deleteAlbum state albumName of
        Right updatedState -> Right (Just "Album deleted.", updatedState)
        Left err -> Left err

    UpdateAlbum oldTitle newTitle artist year ->
      let newAlbum = Album newTitle artist year [] []
      in case updateAlbum state oldTitle newAlbum of
           Right updatedState -> Right (Just "Album updated.", updatedState)
           Left err -> Left err
-- --------------------------------------------------------------------------------------------------------------

-- For sub-albums -------------------------------------------------------------------------------------------------------

    AddSubAlbum parentTitle title artist year ->
      case addSubAlbum state parentTitle title artist year of
        Right newState -> Right (Just "Sub-album added.", newState)
        Left err -> Left err

    RemoveSubAlbum parentTitle subAlbumTitle ->
      case removeSubAlbum state parentTitle subAlbumTitle of
        Right newState -> Right (Just "Sub-album removed.", newState)
        Left err -> Left err

    UpdateSubAlbum parentTitle subAlbumTitle newTitle newArtist newYear ->
      let updatedSubAlbum = Album { albumTitle = newTitle, artistName = newArtist, releaseYear = newYear, songs = [], subAlbums = [] }
          updatedAlbums = updateSubAlbum (albums state) parentTitle subAlbumTitle updatedSubAlbum
      in case updatedAlbums of
           [] -> Left ("Parent album with title '" ++ parentTitle ++ "' not found.")
           _  -> Right (Just "Sub-album updated.", state { albums = updatedAlbums })


-- --------------------------------------------------------------------------------------------------------------

-- For duration -------------------------------------------------------------------------------------------------------

    CalculateDuration albumName ->
      case calculateAlbumDuration state albumName of
        Right dur -> Right (Just $ "Total duration: " ++ show dur ++ " seconds", state)
        Left err -> Left err

-- --------------------------------------------------------------------------------------------------------------

-- For listing -------------------------------------------------------------------------------------------------------

    ListAlbums ->
      let albumList = map (\album -> albumTitle album ++ " by " ++ artistName album ++ " (" ++ show (releaseYear album) ++ ")") (albums state)
          output = if null albumList
                   then "No albums found."
                   else unlines albumList
      in Right (Just output, state)

    ListSubAlbums albumName ->
      case findAlbum (albums state) albumName of
        Just album ->
          let subAlbumList = map albumTitle (subAlbums album)
              output = if null subAlbumList
                       then "No sub-albums found in this album."
                       else unlines subAlbumList
          in Right (Just output, state)
        Nothing -> Left "Album not found."

    ListSongs albumName ->
      case findAlbum (albums state) albumName of
        Just album ->
          let sortedSongs = L.sortBy (comparing trackNumber) (songs album)
              songList = map (\song -> show (trackNumber song) ++ ": " ++ songTitle song) sortedSongs
              output = if null songList
                       then "No songs found in this album."
                       else unlines songList
          in Right (Just output, state)
        Nothing -> Left "Album not found."

-- --------------------------------------------------------------------------------------------------------------

-- For help message -------------------------------------------------------------------------------------------------------

    Help -> 
        Right (Just helpMessage, state)

helpMessage :: String
helpMessage = unlines
  [ "Available Commands:"
  , "1. create-album <title> <artist> <year>: Create a new album."
  , "2. list-albums: List all albums."
  , "3. delete-album <albumName>: Delete an album."
  , "4. update-album <oldTitle> <newTitle> <artist> <year>: Update album details."
  , "5. calculate-duration <albumName>: Calculate the total duration of an album."
  , "6. add-song <albumName> <trackNumber> <title> <minutes>:<seconds>: Add a song to an album."
  , "7. remove-song <albumName> <songTitle>: Remove a song from an album."
  , "8. update-song <albumName> <oldSongTitle> <trackNumber> <title> <minutes>:<seconds>: Update a song. Or use <minutes> <seconds> with space between them."
  , "9. add-sub-album <albumName> <subAlbumName>: Add sub-album to an album."
  , "10. remove-sub-album <albumName> <subAlbumName>: Remove sub-album from an album."
  , "11. update-sub-album <albumName> <subAlbumName> <newAlbumName> <newArtist> <year>: Update sub-album in album."
  , "12. list-songs <albumName>: List all songs in an album."
  , "13. list-sub-albums <albumName>: List all sub-albums in an album."
  , "14. help: Show this help message."
  ]



-- | An entity which represets user input.
-- It should match the grammar from Laboratory work #1.
-- Currently it has no constructors but you can introduce
-- as many as needed.

-- * data Query

-- | The instances are needed basically for tests
-- * instance Eq Query where
-- *   (==) _ _= False

-- * instance Show Query where
-- *   show _ = ""

-- | Parses user's input.
-- The function must have tests.
-- * parseQuery :: String -> Either String Query
-- * parseQuery _ = Left "Not implemented 2"

-- | An entity which represents your program's state.
-- Currently it has no constructors but you can introduce
-- as many as needed.
-- * data State

-- | Creates an initial program's state.
-- It is called once when the program starts.
-- * emptyState :: State
-- * emptyState = error "Not implemented 1"

-- | Updates a state according to a query.
-- This allows your program to share the state
-- between repl iterations.
-- Right contains an optional message to print and
-- an updated program's state.
-- * stateTransition :: State -> Query -> Either String (Maybe String, State)
-- * stateTransition _ _ = Left "Not implemented 3"


-- ----------------------------------------------------------------------------
-- maybe will be useful later:


-- parseQuery :: String -> Either String Query
-- parseQuery input =
--   let tokens = words input
--   in case tokens of
--        ("create-album" : title : artist : yearStr : _) ->
--          case reads yearStr of
--            [(year, "")] -> Right $ CreateAlbum title artist year
--            _ -> Left "Invalid year format"
--        ("list-albums" : _) ->
--          Right ListAlbums
--        ("delete-album" : albumName : _) ->
--          Right $ DeleteAlbum albumName
--        ("update-album" : oldTitle : newTitle : artist : yearStr : _) ->
--          case reads yearStr of
--            [(year, "")] -> Right $ UpdateAlbum oldTitle newTitle artist year
--            _ -> Left "Invalid year format"
--        ("calculate-duration" : albumName : _) ->
--          Right $ CalculateDuration albumName
--        ("add-song" : albumName : rest) ->
--          let songTokens = rest
--         in case parseSong songTokens of
--               Right parsedSong -> Right $ AddSong albumName parsedSong
--               Left err -> Left err
--        ("remove-song" : albumName : songTitleToRemove : _) ->
--               Right $ RemoveSong albumName songTitleToRemove
--        ("update-song" : albumName : songTitleToUpdate : rest) ->
--          let songTokens = rest
--          in case parseSong songTokens of
--               Right parsedSong -> Right $ UpdateSong albumName songTitleToUpdate parsedSong
--               Left err -> Left err
--        ("add-sub-album" : parentAlbumTitle : title : artist : yearStr : _) ->
--          case reads yearStr of
--            [(year, "")] -> Right $ AddSubAlbum parentAlbumTitle title artist year
--            _ -> Left "Invalid year format"
--        ("remove-sub-album" : parentAlbumTitle : subAlbumTitle : _) ->
--          Right $ RemoveSubAlbum parentAlbumTitle subAlbumTitle
--        ("update-sub-album" : parentAlbumTitle : subAlbumTitle  : newTitle : newArtist : yearStr : _) ->
--          case reads yearStr of
--            [(year, "")] -> Right $ UpdateSubAlbum parentAlbumTitle subAlbumTitle  newTitle newArtist year
--            _ -> Left "Invalid year format"
--        ("list-songs" : albumName : _) ->
--          Right $ ListSongs albumName
--        ("list-sub-albums" : albumName : _) ->
--          Right $ ListSubAlbums albumName
--        ("help" : _) ->
--          Right Help
--        _ -> Left "Unknown command"


--orF :: Either String a -> Either String a -> Either String a
--orF (Right x) _ = Right x
--orF (Left _) y  = y

-- parseSong :: [String] -> Either String Song
-- parseSong tokens =
--   case tokens of
--     (trackStr : titleWords) ->
--       let title = unwords (init titleWords)
--           lastTwoWords = take 2 $ reverse titleWords
--           titleWhenSpace = unwords ( take (length titleWords - 2) titleWords)
--       in case reads trackStr of
--           [(tn, "")] 
--             -> orF
--              (parseDurationWithColon (last titleWords) >>= \dur -> Right (Song tn title dur))
--                 (parseDurationWithoutColon (reverse lastTwoWords) >>= \dur -> Right (Song tn titleWhenSpace dur))
--           _ -> Left "Song parsing error"
--     _ -> Left "Song parsing error"

--parseDurationWithColon :: String -> Either String (Int, Int)
--parseDurationWithColon durationStr =
--  case break (== ':') durationStr of
--    (minutesStr, ':' : secondsStr) ->
--      case (reads minutesStr, reads secondsStr) of
--        ([(minutes, "")], [(seconds, "")]) -> Right (minutes, seconds)
--        _ -> Left "Invalid duration format"
--    _ -> Left "Invalid duration format"
--
--parseDurationWithoutColon :: [String] -> Either String (Int, Int)
--parseDurationWithoutColon [minutesStr, secondsStr] =
--  case (reads minutesStr, reads secondsStr) of
--    ([(minutes, "")], [(seconds, "")]) -> Right (minutes, seconds)
--    _ -> Left "Invalid duration format"
--parseDurationWithoutColon _ = Left "Invalid duration format"