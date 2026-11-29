{-# LANGUAGE OverloadedStrings #-}
module Kpedu.Utils where

import Kpedu.State
import Kpedu.Buffer
import System.Directory
import System.FilePath
import System.IO.Error
import qualified Data.Text as T
import qualified Data.Text.IO as T (readFile, writeFile)
import Control.Exception
import Control.Monad

openPath :: KpeduState -> FilePath -> IO KpeduState
openPath st path = do
  dirP <- doesDirectoryExist path
  if dirP then do
    r <- tryJust (guard . isPermissionError) $ getDirectoryContents path
    case r of
      Left ex -> return st { notice = "Not allowed to open folder" }
      Right content -> do
        fullDir <- makeAbsolute path
        setCurrentDirectory path
        return st { buffer = Folder { fsZipper = ([], content)
                                    , folderPath = fullDir
                                    }
                  , notice = ""}
    else do
    b <- doesFileExist path
    p <- makeAbsolute . dropFileName $ path
    abs <- makeAbsolute path -- readFile needs absolute
    setCurrentDirectory p
    r <- try $ (if b then T.readFile abs
                else return "") :: IO (Either IOError T.Text)
    case r of
      Left _ -> return st { notice = "Can't open file" }
      Right content -> do
        return st { buffer = TextFile { textZipper = initTextZipper (T.unpack content)
                                      , filePath = path
                                      , unsaved = False
                                      , history = ([],[])
                                      }
                  , notice = "" }

saveFile :: KpeduState -> IO KpeduState
saveFile st = do
  let TextFile zip path _ his = buffer st
      (TextZipper (xs,ys) _) = zip
      content = T.unlines (reverse xs ++ ys)
  if not . null $ path then do
    T.writeFile path content
    return st { buffer = TextFile { textZipper = zip
                                  , filePath = path
                                  , unsaved = False
                                  , history = his
                                  }
              , notice = "" }
    else return st

saveFilePath :: KpeduState -> FilePath -> IO KpeduState
saveFilePath st path = do
  let TextFile zip _ _ his = buffer st
      (TextZipper (xs,ys) _) = zip
      content = T.unlines (reverse xs ++ ys)
  if not . null $ path then do
    T.writeFile path content
    return st { buffer = TextFile { textZipper = zip
                                  , filePath = path
                                  , unsaved = False
                                  , history = his
                                  }
              , notice = ""}
    else return st

helpText :: String
helpText = unlines [
  "Welcome to kpedu!",
  "",
  "# Movement",
  "",
  "First lets go over the basic movement keys.",
  "Use C-f C-b C-p and C-n to move. These are the same as in Emacs",
  "(to help remember, know that they are short for",
  "forward, back, previous & next)",
  "",
  "Next, if you need a bit more speed,",
  "you can use C-v and C-g to scroll the screen 30 lines at a time.",
  "You can also use C-w and C-r to jump between the beginning",
  "and end of the file.",
  "",
  "# Editing",
  "",
  "You can type text by... typing text",
  "Deleting text can be done with backscape for backward deletion",
  "delete for backward deletion and C-k to delete whole lines.",
  "",
  "You can also undo and redo edits with C-u and C-y",
  "",
  "# Commands",
  "",
  "Here is a complete list of commands in kpedu:",
  "\t fault - Crashes kpedu",
  "\t quit - Exits kpedu",
  "\t tutorial - Brings up the tutorial screen ",
  "\t help - Opens up this document ",
  "\t write - Writes the current file to disc",
  "\t write PATH - Writes the current document",
  "\t  to the specified path on disc",
  "\t open PATH - Opens the specifed path",
  "",
  "Some commands have some additional behaviour as well.",
  "Every command which could cause a loss in progress (except fault)",
  "will refuse to run if you have unsaved changes, unless you append a",
  "! to the beginning of the command (i.e. !quit)."
  ]
