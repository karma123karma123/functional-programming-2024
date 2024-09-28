module Lib1
    ( completions
    ) where

-- | This function returns a list of words
-- to be autocompleted in your program's repl.
completions :: [String]
completions = ["create-album","list-albums","delete-album","update-album","calculate-duration","add-song", "remove-song", "update-song", "add-sub-album","remove-sub-album","update-sub-album","list-songs","list-sub-albums","help"]
