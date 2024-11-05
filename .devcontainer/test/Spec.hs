{-# LANGUAGE ImportQualifiedPost #-}
import Test.Tasty ( TestTree, defaultMain, testGroup )
import Test.Tasty.HUnit ( testCase, (@?=), assertFailure)
import Test.Tasty.QuickCheck
import Test.QuickCheck.Monadic (monadicIO, run, assert)
import Control.Concurrent.STM (newTVarIO, readTVarIO)
import Control.Concurrent (newChan, forkIO)
import Data.Char

import Lib1 qualified
import Lib2 qualified
import Lib3 qualified

--stack test --ta "--num-threads=1"

instance Arbitrary Lib3.Statements where
    arbitrary = do
        isBatch <- arbitrary
        if isBatch
            then do
                queries <- listOf arbitraryQuery
                return $ Lib3.Batch queries
            else Lib3.Single <$> arbitraryQuery

arbitraryQuery :: Gen Lib2.Query
arbitraryQuery =  oneof
        [ Lib2.CreateAlbum <$> validAlbumName <*> validArtistName <*> positiveYear
        ]
    where
    validAlbumName :: Gen String
    validAlbumName = suchThat (arbitrary `suchThat` (not . null)) (all isAlphaNum)
    validArtistName :: Gen String
    validArtistName = suchThat (arbitrary `suchThat` (not . null)) (all isAlphaNum)
    positiveYear :: Gen Int
    positiveYear = suchThat arbitrary (> 0)


prop_renderParse :: Lib3.Statements -> Bool
prop_renderParse statements =
    Lib3.parseStatements (Lib3.renderStatements statements) == Right (statements, "")

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests = testGroup "Tests" [unitTests, propertyTests]

unitTests :: TestTree
unitTests = testGroup "Lib tests" [lib1Tests, lib2Tests, batchParsingTests]

lib1Tests :: TestTree
lib1Tests = testGroup "Lib1 tests"
  [ testCase "List of completions is not empty" $
      null Lib1.completions @?= False ]

lib2Tests :: TestTree
lib2Tests = testGroup "Lib2 tests" [
    testCase "Parsing a valid create-album command" $
      Lib2.parseQuery "create-album \"My-Album\" \"My-Artist\" 2024" @?=
      Right (Lib2.CreateAlbum "\"My-Album\"" "\"My-Artist\"" 2024)
  , testCase "Parsing a valid list-albums command" $
      Lib2.parseQuery "list-albums" @?=
      Right Lib2.ListAlbums
  , testCase "Parsing a valid delete-album command" $
      Lib2.parseQuery "delete-album \"My-Album\"" @?=
      Right (Lib2.DeleteAlbum "\"My-Album\"")
  , testCase "Parsing an invalid command" $
      Lib2.parseQuery "invalid-command" @?=
      Left "Invalid query"
  , testCase "Parsing a valid add-song command" $
      Lib2.parseQuery "add-song \"My-Album\" 1 \"My-Song\" 3:45" @?=
      let song = Lib2.Song { Lib2.trackNumber = 1, Lib2.songTitle = "\"My-Song\"", Lib2.duration = (3, 45) }
      in Right (Lib2.AddSong "\"My-Album\"" song)
  , testCase "Parsing a valid calculate-duration command" $
      Lib2.parseQuery "calculate-duration \"My-Album\"" @?=
      Right (Lib2.CalculateDuration "\"My-Album\"")
  ]

batchParsingTests :: TestTree
batchParsingTests = testGroup "Batch Parsing Tests"
  [ testCase "Successful batch parsing with valid commands" $
   let input = "BEGIN\nlist-albums;\nEND"
       parsed = Lib3.parseStatements input
     in case parsed of
        Right (statements, _) -> do
          let rendered = Lib3.renderStatements statements
          let expected = "BEGIN\n" ++ case Lib2.parseQuery "list-albums" of
                                        Right query -> Lib3.renderQuery query
                                        Left err -> error ("Parse error for 'list-albums': " ++ err)
                        ++ "\nEND\n"
          rendered @?= expected
        Left err -> assertFailure $ "Failed to parse statements: " ++ err

  , testCase "Failed batch parsing with invalid command" $ do
      let result = Lib3.parseStatements "BEGIN\ninvalid-command;\nEND"
      result @?= Left "Failed to parse command: invalid-command with error: Invalid query"
  ]

propertyTests :: TestTree
propertyTests = testGroup "Property tests" [
    testProperty "Preserves state with save/load" testSaveLoadState,
    testProperty "Preserves more complex state with save/load" testSaveLoadComplexState,
    testProperty "Preserves state with generation" prop_renderParse
  ]

testSaveLoadState :: Property
testSaveLoadState = monadicIO $ do
    stateVar <- run $ newTVarIO Lib2.emptyState
    ioChan <- run newChan

    _ <- run $ forkIO $ Lib3.storageOpLoop ioChan

    let createAlbumCommand = "create-album TestAlbum TestArtist 2024"
        saveCommand = "save"
        loadCommand = "load"

    run $ case Lib3.parseCommand createAlbumCommand of
            Right (command, _) -> do
                _ <- Lib3.stateTransition stateVar command ioChan
                case Lib3.parseCommand saveCommand of
                    Right (command2, _) -> do
                        _ <- Lib3.stateTransition stateVar command2 ioChan
                        return ()
                    Left err -> error $ "Error parsing save command: " ++ err
            Left err -> error $ "Error parsing create album command: " ++ err

    loadedStateVar <- run $ newTVarIO Lib2.emptyState
    run $ case Lib3.parseCommand loadCommand of
        Right (command3, _) -> do
            _ <- Lib3.stateTransition loadedStateVar command3 ioChan
            return ()
        Left err -> error $ "Error parsing load command: " ++ err

    savedState <- run $ readTVarIO stateVar
    loadedState <- run $ readTVarIO loadedStateVar
    let savedStateStr = Lib3.renderStatements $ Lib3.marshallState savedState
    let loadedStateStr = Lib3.renderStatements $ Lib3.marshallState loadedState

    Test.QuickCheck.Monadic.assert (savedStateStr == loadedStateStr)

    return ()


testSaveLoadComplexState :: Property
testSaveLoadComplexState = monadicIO $ do
    stateVar2 <- run $ newTVarIO Lib2.emptyState
    ioChan2 <- run newChan

    _ <- run $ forkIO $ Lib3.storageOpLoop ioChan2

    let createAlbumCommand = "create-album TestAlbum2 TestArtist2 2024"
        addSongCommand = "add-song TestAlbum2 1 Name 1:0"
        saveCommand = "save"
        loadCommand = "load"

    run $ case Lib3.parseCommand createAlbumCommand of
            Right (command, _) -> do
                _ <- Lib3.stateTransition stateVar2 command ioChan2
                case Lib3.parseCommand addSongCommand of
                    Right (command2, _) -> do
                        _ <- Lib3.stateTransition stateVar2 command2 ioChan2
                        case Lib3.parseCommand saveCommand of
                            Right (command3, _) -> do
                                _ <- Lib3.stateTransition stateVar2 command3 ioChan2
                                return ()
                            Left err -> error $ "Error parsing save command: " ++ err
                    Left err -> error $ "Error parsing add song command: " ++ err
            Left err -> error $ "Error parsing create album command: " ++ err

    loadedStateVar2 <- run $ newTVarIO Lib2.emptyState
    run $ case Lib3.parseCommand loadCommand of
        Right (command3, _) -> do
            _ <- Lib3.stateTransition loadedStateVar2 command3 ioChan2
            return ()
        Left err -> error $ "Error parsing load command: " ++ err


    savedState2 <- run $ readTVarIO stateVar2
    loadedState2 <- run $ readTVarIO loadedStateVar2
    let savedStateStr2 = Lib3.renderStatements $ Lib3.marshallState savedState2
    let loadedStateStr2 = Lib3.renderStatements $ Lib3.marshallState loadedState2

    Test.QuickCheck.Monadic.assert (savedStateStr2 == loadedStateStr2)

    return ()


