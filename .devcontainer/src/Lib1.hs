module Lib1
    ( completions
    ) where

-- | This function returns a list of words
-- to be autocompleted in your program's repl.
completions :: [String]
completions = ["album","album-title","artist-name","release-year","album-content","song-list","sub-album-list","song","track-number","song-title","duration","year","minutes","seconds","string","integer","four-digit-number","two-digit-number","program-functions","create-my-album","add <song> to <album>", "remove <song>", "update <song>","update <album-name>","remove-my-album","calculate <duration>","exit"]
