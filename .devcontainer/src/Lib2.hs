{-# LANGUAGE InstanceSigs #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use <|>" #-}

module Lib2
    ( Query(..),
    parseQuery,
    State(..),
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

emptyState :: State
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


type Parser a = String -> Either String (a, String)


integerParser :: Parser Integer
integerParser [] = Left "empty input, cannot parse a number"
integerParser str =
    let
        digits = L.takeWhile C.isDigit str
        rest = drop (length digits) str
    in
        case digits of
            [] -> Left "not a number"
            _ -> Right (read digits, rest)


whitespaceParser :: Parser String
whitespaceParser input = 
    let (spaces, rest) = span (== ' ') input
    in if null spaces then Left "no spaces found" else Right (spaces, rest)

wordParser :: Parser String
wordParser input = 
    let (word, rest) = span (/= ' ') input
    in if null word then Left "no word found" else Right (word, rest)
      

orElse :: Either String Query -> Either String Query -> Either String Query
orElse (Right res) _ = Right res 
orElse (Left _) (Right res) = Right res 
orElse (Left _) (Left err) = Left err  

orElse' :: Parser a -> Parser a -> Parser a
orElse' parser1 parser2 input =
  case parser1 input of
    Left _  -> parser2 input  
    result  -> result  

parseQuery :: String -> Either String Query
parseQuery input =
  createAlbumParser input `orElse`
  listAlbumsParser input `orElse`
  deleteAlbumParser input `orElse`
  updateAlbumParser input `orElse`
  calculateDurationParser input `orElse`
  addSongParser input `orElse`
  removeSongParser input `orElse`
  updateSongParser input `orElse`
  addSubAlbumParser input `orElse`
  removeSubAlbumParser input `orElse`
  updateSubAlbumParser input `orElse`
  listSongsParser input `orElse`
  listSubAlbumsParser input `orElse`
  helpParser input `orElse`
  errorParser input


createAlbumParser :: String -> Either String Query
createAlbumParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, rest1) 
      | command == "create-album" ->
        case whitespaceParser rest1 of
          Left err -> Left err
          Right (_, rest2) ->
            case wordParser rest2 of
              Left err -> Left err
              Right (albumName, rest3) ->
                case whitespaceParser rest3 of
                  Left err -> Left err
                  Right (_, rest4) ->
                    case wordParser rest4 of
                      Left err -> Left err
                      Right (artist, rest5) ->
                        case whitespaceParser rest5 of
                          Left err -> Left err
                          Right (_, rest6) ->
                            case integerParser rest6 of
                              Left _ -> Left "Invalid year format"
                              Right (yearInteger, _) ->
                                let year = fromIntegral yearInteger
                                in Right (CreateAlbum albumName artist year)
      | otherwise -> Left "Expected 'create-album'"

listAlbumsParser :: String -> Either String Query
listAlbumsParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, _) 
      | command == "list-albums" -> Right ListAlbums
      | otherwise -> Left "Expected 'list-albums'"

deleteAlbumParser :: String -> Either String Query
deleteAlbumParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, rest1)
      | command == "delete-album" ->
          case whitespaceParser rest1 of
            Left err -> Left err
            Right (_, rest2) ->
              case wordParser rest2 of
                Left err -> Left err
                Right (albumName, _) -> Right (DeleteAlbum albumName)
      | otherwise -> Left "Expected 'delete-album'"

updateAlbumParser :: String -> Either String Query
updateAlbumParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, rest1)
      | command == "update-album" ->
          case whitespaceParser rest1 of
            Left err -> Left err
            Right (_, rest2) ->
              case wordParser rest2 of
                Left err -> Left err
                Right (albumName, rest3) ->
                  case whitespaceParser rest3 of
                    Left err -> Left err
                    Right (_, rest4) ->
                      case wordParser rest4 of
                        Left err -> Left err
                        Right (newAlbumName, rest5) ->
                          case whitespaceParser rest5 of
                            Left err -> Left err
                            Right (_, rest6) ->
                              case wordParser rest6 of
                                Left err -> Left err
                                Right (artist, rest7) ->
                                  case whitespaceParser rest7 of
                                    Left err -> Left err
                                    Right (_, rest8) ->
                                      case integerParser rest8 of
                                        Left err -> Left err
                                        Right (newYearInteger, _) ->
                                          Right (UpdateAlbum albumName newAlbumName artist (fromIntegral newYearInteger))
      | otherwise -> Left "Expected 'update-album'"

calculateDurationParser :: String -> Either String Query
calculateDurationParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, rest1)
      | command == "calculate-duration" ->
          case whitespaceParser rest1 of
            Left err -> Left err
            Right (_, rest2) ->
              case wordParser rest2 of
                Left err -> Left err
                Right (albumName, _) ->
                  Right (CalculateDuration albumName)
      | otherwise -> Left "Expected 'calculate-duration'"

addSongParser :: String -> Either String Query
addSongParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, rest1)
      | command == "add-song" ->
          case whitespaceParser rest1 of
            Left _ -> Left "Song parsing error"
            Right (_, rest2) ->
              case wordParser rest2 of
                Left _ -> Left "Song parsing error"
                Right (alb, rest3) ->
                  case whitespaceParser rest3 of
                    Left _ -> Left "Song parsing error"
                    Right (_, rest4) ->
                      case integerParser rest4 of
                        Left _ -> Left "Song parsing error"
                        Right (tnInteger, rest5) ->
                          let tn = fromIntegral tnInteger in
                            case whitespaceParser rest5 of
                              Left _ -> Left "Song parsing error"
                              Right (_, rest6) ->
                                case wordParser rest6 of
                                  Left _ -> Left "Song parsing error"
                                  Right (songT, rest7) ->
                                    case whitespaceParser rest7 of
                                      Left _ -> Left "Song parsing error"
                                      Right (_, rest8) ->
                                        case (parseDurationWithColon `orElse'` parseDurationWithoutColon) rest8 of
                                          Left _ -> Left "Invalid duration format"
                                          Right (dur, _) ->
                                            Right (AddSong alb (Song tn songT dur))
      | otherwise -> Left "Expected 'add-song'"

removeSongParser :: String -> Either String Query
removeSongParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, rest1)
      | command == "remove-song" ->
          case whitespaceParser rest1 of
            Left _ -> Left "Song parsing error"
            Right (_, rest2) ->
              case wordParser rest2 of
                Left _ -> Left "Song parsing error"
                Right (albumName, rest3) ->
                  case whitespaceParser rest3 of
                    Left _ -> Left "Song parsing error"
                    Right (_, rest4) ->
                      case wordParser rest4 of
                        Left _ -> Left "Song parsing error"
                        Right (songT, _) ->
                          Right (RemoveSong albumName songT)
      | otherwise -> Left "Expected 'remove-song'"

updateSongParser :: String -> Either String Query
updateSongParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, rest1)
      | command == "update-song" ->
          case whitespaceParser rest1 of
            Left _ -> Left "Song parsing error"
            Right (_, rest2) ->
              case wordParser rest2 of
                Left _ -> Left "Song parsing error"
                Right (albumName, rest3) ->
                  case whitespaceParser rest3 of
                    Left _ -> Left "Song parsing error"
                    Right (_, rest4) ->
                      case wordParser rest4 of
                        Left _ -> Left "Song parsing error"
                        Right (songT, rest5) ->
                          case whitespaceParser rest5 of
                            Left _ -> Left "Song parsing error"
                            Right (_, rest6) ->
                              case integerParser rest6 of
                                Left _ -> Left "Song parsing error"
                                Right (tnInteger, rest7) ->
                                  let tn = fromIntegral tnInteger
                                  in case whitespaceParser rest7 of
                                       Left _ -> Left "Song parsing error"
                                       Right (_, rest8) ->
                                         case wordParser rest8 of
                                           Left _ -> Left "Song parsing error"
                                           Right (newSongTitle, rest9) ->
                                             case whitespaceParser rest9 of
                                               Left _ -> Left "Song parsing error"
                                               Right (_, rest10) ->
                                                 case (parseDurationWithColon `orElse'` parseDurationWithoutColon) rest10 of
                                                   Left _ -> Left "Invalid duration format"
                                                   Right (dur, _) ->
                                                     Right (UpdateSong albumName songT (Song tn newSongTitle dur))
      | otherwise -> Left "Expected 'update-song'"

addSubAlbumParser :: String -> Either String Query
addSubAlbumParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, rest1)
      | command == "add-sub-album" ->
          case whitespaceParser rest1 of
            Left err -> Left err
            Right (_, rest2) ->
              case wordParser rest2 of
                Left err -> Left err
                Right (albumName, rest3) ->
                  case whitespaceParser rest3 of
                    Left err -> Left err
                    Right (_, rest4) ->
                      case wordParser rest4 of
                        Left err -> Left err
                        Right (subAlbumName, rest5) ->
                          case whitespaceParser rest5 of
                            Left err -> Left err
                            Right (_, rest6) ->
                              case wordParser rest6 of
                                Left err -> Left err
                                Right (artist, rest7) ->
                                  case whitespaceParser rest7 of
                                    Left err -> Left err
                                    Right (_, rest8) ->
                                      case integerParser rest8 of
                                        Left err -> Left err
                                        Right (yearInteger, _) ->
                                          let year = fromIntegral yearInteger
                                          in Right (AddSubAlbum albumName subAlbumName artist year)
      | otherwise -> Left "Expected 'add-sub-album'"

removeSubAlbumParser :: String -> Either String Query
removeSubAlbumParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, rest1)
      | command == "remove-sub-album" ->
          case whitespaceParser rest1 of
            Left err -> Left err
            Right (_, rest2) ->
              case wordParser rest2 of
                Left err -> Left err
                Right (albumName, rest3) ->
                  case whitespaceParser rest3 of
                    Left err -> Left err
                    Right (_, rest4) ->
                      case wordParser rest4 of
                        Left err -> Left err
                        Right (subAlbumName, _) ->
                          Right (RemoveSubAlbum albumName subAlbumName)
      | otherwise -> Left "Expected 'remove-sub-album'"

updateSubAlbumParser :: String -> Either String Query
updateSubAlbumParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, rest1)
      | command == "update-sub-album" ->
          case whitespaceParser rest1 of
            Left err -> Left err
            Right (_, rest2) ->
              case wordParser rest2 of
                Left err -> Left err
                Right (albumName, rest3) ->
                  case whitespaceParser rest3 of
                    Left err -> Left err
                    Right (_, rest4) ->
                      case wordParser rest4 of
                        Left err -> Left err
                        Right (subAlbumName, rest5) ->
                          case whitespaceParser rest5 of
                            Left err -> Left err
                            Right (_, rest6) ->
                              case wordParser rest6 of
                                Left err -> Left err
                                Right (newSubAlbumName, rest7) ->
                                  case whitespaceParser rest7 of
                                    Left err -> Left err
                                    Right (_, rest8) ->
                                      case wordParser rest8 of
                                        Left err -> Left err
                                        Right (artist, rest9) ->
                                          case whitespaceParser rest9 of
                                            Left err -> Left err
                                            Right (_, rest10) ->
                                              case integerParser rest10 of
                                                Left err -> Left err
                                                Right (newYearInteger, _) ->
                                                  let newYear = fromIntegral newYearInteger
                                                  in Right (UpdateSubAlbum albumName subAlbumName newSubAlbumName artist newYear)
      | otherwise -> Left "Expected 'update-sub-album'"    

listSongsParser :: String -> Either String Query
listSongsParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, rest1)
      | command == "list-songs" ->
          case whitespaceParser rest1 of
            Left err -> Left err
            Right (_, rest2) ->
              case wordParser rest2 of
                Left err -> Left err
                Right (albumName, _) ->
                  Right (ListSongs albumName)
      | otherwise -> Left "Expected 'list-songs'"

listSubAlbumsParser :: String -> Either String Query
listSubAlbumsParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, rest1)
      | command == "list-sub-albums" ->
          case whitespaceParser rest1 of
            Left err -> Left err
            Right (_, rest2) ->
              case wordParser rest2 of
                Left err -> Left err
                Right (albumName, _) ->
                  Right (ListSubAlbums albumName)
      | otherwise -> Left "Expected 'list-sub-albums'"

helpParser :: String -> Either String Query
helpParser input =
  case wordParser input of
    Left err -> Left err
    Right (command, _) 
      | command == "help" -> Right Help
      | otherwise -> Left "Expected 'help'"

errorParser :: String -> Either String Query
errorParser _ = Left "Invalid query"



-- Parses duration in the format "minutes:seconds"
parseDurationWithColon :: Parser (Int, Int)
parseDurationWithColon input = 
  case break (== ':') input of
    (minutesStr, ':' : rest) -> 
      case break (== ' ') rest of
        (secondsStr, remaining) -> 
          case (reads minutesStr, reads secondsStr) of
            ([(minutes, "")], [(seconds, "")]) -> Right ((minutes, seconds), remaining)
            _ -> Left "Invalid duration format"
    _ -> Left "Invalid duration format"

-- Parses duration in the format "minutes seconds"
parseDurationWithoutColon :: Parser (Int, Int)
parseDurationWithoutColon input = 
  let (minutesStr, rest1) = span (/= ' ') input
      (secondsStr, rest2) = span (/= ' ') (dropWhile (== ' ') rest1)
      remaining = dropWhile (== ' ') rest2
  in case (reads minutesStr, reads secondsStr) of
       ([(minutes, "")], [(seconds, "")]) -> Right ((minutes, seconds), remaining)
       _ -> Left "Invalid duration format"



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


updateAlbum :: State -> String -> Album -> Either String State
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

addSong :: State -> String -> Song -> Either String State
addSong state albumName newSong =
  case findAlbum (albums state) albumName of
    Just album ->
      let updatedAlbum = album { songs = newSong : songs album }
          updatedAlbums = updateAlbumInState (albums state) albumName updatedAlbum
      in Right $ state { albums = updatedAlbums }
    Nothing -> Left "Album not found."

removeSong :: State -> String -> String -> Either String State
removeSong st albumName songTitleToRemove =
  case findAlbum (albums st) albumName of
    Just album ->
      let updatedSongs = filter (\song -> songTitle song /= songTitleToRemove) (songs album)
          updatedAlbum = album { songs = updatedSongs }
          updatedAlbums = updateAlbumInState (albums st) albumName updatedAlbum
      in Right $ st { albums = updatedAlbums }
    Nothing -> Left "Album not found."


updateSong :: State -> String -> String -> Song -> Either String State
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
calculateAlbumDuration :: State -> String -> Either String Int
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

deleteAlbum :: State -> String -> Either String State
deleteAlbum st albumName =
  let existingAlbums = albums st
  in if any (\album -> albumTitle album == albumName) existingAlbums
     then let updatedAlbums = filter ((/= albumName) . albumTitle) existingAlbums
          in Right $ st { albums = updatedAlbums }
     else Left "Album not found"

addSubAlbum :: State -> String -> String -> String -> Int -> Either String State
addSubAlbum state parentTitle title artist year =
  case findAlbum (albums state) parentTitle of
    Just parentAlbum ->
      let newSubAlbum = Album title artist year [] []
          updatedParent = parentAlbum { subAlbums = newSubAlbum : subAlbums parentAlbum }
          updatedAlbums = updateAlbumInState (albums state) parentTitle updatedParent
      in Right $ state { albums = updatedAlbums }
    Nothing -> Left "Parent album not found."

removeSubAlbum :: State -> String -> String -> Either String State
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

stateTransition :: State -> Query -> Either String (Maybe String, State)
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