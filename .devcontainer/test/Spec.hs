{-# LANGUAGE ImportQualifiedPost #-}
import Test.Tasty ( TestTree, defaultMain, testGroup )
import Test.Tasty.HUnit ( testCase, (@?=) )

import Lib1 qualified
import Lib2 qualified

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests = testGroup "Tests" [unitTests]

unitTests :: TestTree
unitTests = testGroup "Lib tests" [lib1Tests, lib2Tests]

lib1Tests :: TestTree
lib1Tests = testGroup "Lib1 tests"
  [ testCase "List of completions is not empty" $
      null Lib1.completions @?= False ]

lib2Tests :: TestTree
lib2Tests = testGroup "Lib2 tests"[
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
      Left "Unknown command"
  , testCase "Parsing an invalid year format" $
      Lib2.parseQuery "create-album \"My-Album\" \"My-Artist\" abc" @?= 
      Left "Invalid year format"
  , testCase "Parsing an incomplete add-song command" $
      Lib2.parseQuery "add-song \"My-Album\" 1 \"My-Song\"" @?= 
      Left "Invalid duration format"
  , testCase "Parsing an incorrect add-song command" $
      Lib2.parseQuery "add-song \"My-Album\" a \"My-Song\" 1:25" @?= 
      Left "Invalid song format"
  , testCase "Parsing a valid add-song command" $
      Lib2.parseQuery "add-song \"My-Album\" 1 \"My-Song\" 3:45" @?=
      let song = Lib2.Song { Lib2.trackNumber = 1, Lib2.songTitle = "\"My-Song\"", Lib2.duration = (3, 45) }
      in Right (Lib2.AddSong "\"My-Album\"" song)
  , testCase "Parsing a valid calculate-duration command" $
      Lib2.parseQuery "calculate-duration \"My-Album\"" @?= 
      Right (Lib2.CalculateDuration "\"My-Album\"")
  ]

