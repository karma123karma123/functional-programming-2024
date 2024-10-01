{-# LANGUAGE InstanceSigs #-}

module Lib2
    ( Query(..),
    parseQuery,
    State(..),
    emptyState,
    stateTransition,
    Song(..)
    ) where


import Data.List (sortBy)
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



parseQuery :: String -> Either String Query
parseQuery input =
  let tokens = words input
  in case tokens of
       ("create-album" : title : artist : yearStr : _) ->
         case reads yearStr of
           [(year, "")] -> Right $ CreateAlbum title artist year
           _ -> Left "Invalid year format"
       ("list-albums" : _) ->
         Right ListAlbums
       ("delete-album" : albumName : _) ->
         Right $ DeleteAlbum albumName
       ("update-album" : oldTitle : newTitle : artist : yearStr : _) ->
         case reads yearStr of
           [(year, "")] -> Right $ UpdateAlbum oldTitle newTitle artist year
           _ -> Left "Invalid year format"
       ("calculate-duration" : albumName : _) ->
         Right $ CalculateDuration albumName
       ("add-song" : albumName : rest) ->
         let songTokens = rest
        in case parseSong songTokens of
              Right parsedSong -> Right $ AddSong albumName parsedSong
              Left err -> Left err
       ("remove-song" : albumName : songTitleToRemove : _) ->
              Right $ RemoveSong albumName songTitleToRemove
       ("update-song" : albumName : songTitleToUpdate : rest) ->
         let songTokens = rest
         in case parseSong songTokens of
              Right parsedSong -> Right $ UpdateSong albumName songTitleToUpdate parsedSong
              Left err -> Left err
       ("add-sub-album" : parentAlbumTitle : title : artist : yearStr : _) ->
         case reads yearStr of
           [(year, "")] -> Right $ AddSubAlbum parentAlbumTitle title artist year
           _ -> Left "Invalid year format"
       ("remove-sub-album" : parentAlbumTitle : subAlbumTitle : _) ->
         Right $ RemoveSubAlbum parentAlbumTitle subAlbumTitle
       ("update-sub-album" : parentAlbumTitle : subAlbumTitle  : newTitle : newArtist : yearStr : _) ->
         case reads yearStr of
           [(year, "")] -> Right $ UpdateSubAlbum parentAlbumTitle subAlbumTitle  newTitle newArtist year
           _ -> Left "Invalid year format"
       ("list-songs" : albumName : _) ->
         Right $ ListSongs albumName
       ("list-sub-albums" : albumName : _) ->
         Right $ ListSubAlbums albumName
       ("help" : _) ->
         Right Help
       _ -> Left "Unknown command"


or2 :: Either String a -> Either String a -> Either String a
or2 (Right x) _ = Right x
or2 (Left _) y  = y

parseSong :: [String] -> Either String Song
parseSong tokens =
  case tokens of
    (trackStr : titleWords) ->
      let title = unwords (init titleWords)
          lastTwoWords = take 2 $ reverse titleWords
          titleWhenSpace = unwords ( take (length titleWords - 2) titleWords)
      in case reads trackStr of
          [(tn, "")] -> or2 (parseDurationWithColon (last titleWords) >>= \dur -> Right (Song tn title dur))
                              (parseDurationWithoutColon (reverse lastTwoWords)  >>= \dur -> Right (Song tn  titleWhenSpace dur))
          _ -> Left "Invalid track number format"
    _ -> Left "Song parsing error"

parseDurationWithColon :: String -> Either String (Int, Int)
parseDurationWithColon durationStr =
  case break (== ':') durationStr of
    (minutesStr, ':' : secondsStr) ->
      case (reads minutesStr, reads secondsStr) of
        ([(minutes, "")], [(seconds, "")]) -> Right (minutes, seconds)
        _ -> Left "Invalid duration format"
    _ -> Left "Colon not found in duration."

parseDurationWithoutColon :: [String] -> Either String (Int, Int)
parseDurationWithoutColon [minutesStr, secondsStr] =
  case (reads minutesStr, reads secondsStr) of
    ([(minutes, "")], [(seconds, "")]) -> Right (minutes, seconds)
    _ -> Left "Invalid minutes or seconds format"
parseDurationWithoutColon _ = Left "Invalid format for duration without colon."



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
stateTransition state (AddSong albumName song) = do
  newState <- addSong state albumName song
  Right (Just "Song added.", newState)

stateTransition state (RemoveSong albumName songT) = do
  newState <- removeSong state albumName songT
  Right (Just "Song removed.", newState)

stateTransition state (UpdateSong albumName oldTitle newSong) = do
  newState <- updateSong state albumName oldTitle newSong
  Right (Just "Song updated.", newState)

-- --------------------------------------------------------------------------------------------------------------

-- For albums -------------------------------------------------------------------------------------------------------

stateTransition st (CreateAlbum title artist year) =
  let newAlbum = Album title artist year [] []
      updatedState = st { albums = newAlbum : albums st }
  in Right (Just "Album created.", updatedState)

stateTransition st (DeleteAlbum albumName) =
  case deleteAlbum st albumName of
    Right updatedState -> Right (Just "Album deleted.", updatedState)
    Left err -> Left err

stateTransition st (UpdateAlbum oldTitle newTitle artist year) =
  let newAlbum = Album newTitle artist year [] []
  in case updateAlbum st oldTitle newAlbum of
       Right updatedState -> Right (Just "Album updated.", updatedState)
       Left err -> Left err

-- --------------------------------------------------------------------------------------------------------------

-- For sub-albums -------------------------------------------------------------------------------------------------------

stateTransition st (AddSubAlbum parentTitle title artist year) =
  addSubAlbum st parentTitle title artist year >>= \newState -> Right (Just "Sub-album added.", newState)

stateTransition st (RemoveSubAlbum parentTitle subAlbumTitle) =
  removeSubAlbum st parentTitle subAlbumTitle >>= \newState -> Right (Just "Sub-album removed.", newState)

stateTransition st (UpdateSubAlbum parentTitle subAlbumTitle newTitle newArtist newYear) =
  let updatedSubAlbum = Album { albumTitle = newTitle, artistName = newArtist, releaseYear = newYear, songs=[], subAlbums = [] }
      updatedAlbums = updateSubAlbum (albums st) parentTitle subAlbumTitle updatedSubAlbum
  in case updatedAlbums of
    [] -> Left ("Parent album with title '" ++ parentTitle ++ "' not found.")
    _  -> Right (Just "Sub-album updated.", st { albums = updatedAlbums })


-- --------------------------------------------------------------------------------------------------------------

-- For duration -------------------------------------------------------------------------------------------------------

stateTransition st (CalculateDuration albumName) =
  case calculateAlbumDuration st albumName of
    Right dur -> Right (Just $ "Total duration: " ++ show dur ++ " seconds", st)
    Left err -> Left err

-- --------------------------------------------------------------------------------------------------------------

-- For listing -------------------------------------------------------------------------------------------------------

stateTransition st ListAlbums =
  let albumList = map (\album -> albumTitle album ++ " by " ++ artistName album ++ " (" ++ show (releaseYear album) ++ ")") (albums st)
      output = if null albumList
               then "No albums found."
               else unlines albumList
  in Right (Just output, st)

stateTransition st (ListSubAlbums albumName) =
  case findAlbum (albums st) albumName of
    Just album ->
      let subAlbumList = map albumTitle (subAlbums album)
          output = if null subAlbumList
                   then "No sub-albums found in this album."
                   else unlines subAlbumList
      in Right (Just output, st)
    Nothing -> Left "Album not found."

stateTransition st (ListSongs albumName) =
  case findAlbum (albums st) albumName of
    Just album ->
      let sortedSongs = sortBy (comparing trackNumber) (songs album)
          songList = map (\song -> show (trackNumber song) ++ ": " ++ songTitle song) sortedSongs
          output = if null songList
                   then "No songs found in this album."
                   else unlines songList
      in Right (Just output, st)
    Nothing -> Left "Album not found."

-- --------------------------------------------------------------------------------------------------------------

-- For help message -------------------------------------------------------------------------------------------------------

stateTransition st Help =
  Right (Just helpMessage, st)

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
