module Kpedu.Input where

import Kpedu.State
import Kpedu.Buffer
import Kpedu.Utils
import System.Exit
import System.FilePath
import System.Directory
import Data.List (isPrefixOf, elemIndex)

-- | Commands which can be autofilled
commands :: [String]
commands = [ "open"
           , "fault"
           , "quit"
           , "tutorial"
           , "write"
           , "help"
           , "!open"
           , "!quit"
           , "!tutorial"]

input :: KpeduState -> IO KpeduState
input st = do
  input <- getChar
  if cmdMode st
    then
    case input of
      '\t' -> fillCommand st
      '\n' -> runCommand st
      '\ESC' -> return st { command = "", cmdMode = False}
      '\DEL' -> return st { command = drop 1 (command st) }
      _ -> return st { command = input : (command st) }
    else
    case buffer st of
      TextFile zip _ _ _ ->
        let textFile = buffer st
        in case input of
          -- Modifying
          '\CAN' -> return st { cmdMode = True }
          '\DEL' -> return st { buffer = applyChange textFile deleteCharBack True }
          '\ESC' -> return st { buffer = applyChange textFile deleteChar True }
          '\EOT' -> return st { buffer = applyChange textFile deleteChar True }
          '\v' -> return st { buffer = applyChange textFile deleteLine True }
          '\NAK' -> return st { buffer = undoChange textFile }
          '\EM' -> return st { buffer = redoChange textFile }
          -- Unmodifying
          '\STX' -> return st { buffer = textFile { textZipper = colBack zip }}
          '\ACK' -> return st { buffer = textFile { textZipper = colForward zip }}
          '\DLE' -> return st { buffer = textFile { textZipper = lineUp zip }}
          '\SO' -> return st { buffer = textFile { textZipper = lineDown zip }}
          '\SOH' -> return st { buffer = textFile { textZipper = lineBeg zip }}
          '\ENQ' -> return st { buffer = textFile { textZipper = lineEnd zip }}
          '\ETB' -> return st { buffer = textFile { textZipper = top zip }}
          '\DC2' -> return st { buffer = textFile { textZipper = bottom zip }}
          '\a' -> return st { buffer = textFile { textZipper =
                                                  iterate lineUp zip !! 30 }}
          '\SYN' -> return st { buffer = textFile { textZipper =
                                                    iterate lineDown zip !! 30 }}
          -- Character insert
          _ -> return st { buffer = applyChange textFile (insertChar input) True }
      Tutorial ->
        case input of
          '\CAN' -> return st { cmdMode = True }
          _ -> return st
      Folder files path ->
        case input of
          '\CAN' -> return st { cmdMode = True }
          '\DLE' -> return st { buffer = Folder (fszUp files) path }
          '\SO' -> return st { buffer = Folder (fszDown files) path }
          '\n' -> case snd $ files of
                    (x:_) -> openPath st x
                    [] -> openPath st ""
          _ -> return st

runCommand :: KpeduState -> IO KpeduState
runCommand st = do
  let unsav = case buffer st of
        TextFile _ _ s _ -> s
        Folder _ _ -> False
        Tutorial -> False
  st <- (case reverse . command $ st of
            "fault" -> return undefined
            "!q" -> exitWith ExitSuccess
            "!quit" -> exitWith ExitSuccess
            "q" -> if unsav
              then return st { notice = "File is unsaved. Force exit with !q" }
              else exitWith ExitSuccess
            "quit" -> if unsav
              then return st { notice = "File is unsaved. Force exit with !quit" }
              else exitWith ExitSuccess
            "!tutorial" -> return st { buffer = Tutorial
                                     , notice = "" }
            "tutorial" -> if unsav
              then return st { notice =
                               "File is unsaved. Force tutorial with !tutorial" }
              else return st { buffer = Tutorial }
            "!help" -> return st { buffer = TextFile (initTextZipper helpText)
                                            "" False ([],[]) }
            "help" -> if unsav
              then return st { notice =
                               "File is unsaved. Force help with !help" }
              else return st { buffer = TextFile (initTextZipper helpText)
                                        "" False ([],[]) }
            'w':' ':file -> saveFilePath st file
            'w':'r':'i':'t':'e':' ':file -> saveFilePath st file
            "w" -> saveFile st
            "write" -> saveFile st
            '!':'o':' ':file -> openPath st file
            '!':'o':'p':'e':'n':' ':file -> openPath st file
            'o':' ':file -> if unsav
              then return st { notice = "File is unsaved. Force open with !o" }
              else openPath st file
            'o':'p':'e':'n':' ':file -> if unsav
              then return st { notice = "File is unsaved. Force open with !open" }
              else openPath st file
            _ -> return st { notice = "Unrecognized command" }
        )
  return st { cmdMode = False, command = "" }

fillCommand :: KpeduState -> IO KpeduState
fillCommand st = do
  case reverse . command $ st of
    'o':' ':file -> do
      p <- fillPath file
      return st { command = reverse ('o':' ' : p) }
    '!':'o':' ':file -> do
      p <- fillPath file
      return st { command = reverse ('!':'o':' ' : p) }
    'o':'p':'e':'n':' ':file -> do
      p <- fillPath file
      return st { command = reverse ("open " ++ p) }
    '!':'o':'p':'e':'n':' ':file -> do
      p <- fillPath file
      return st { command = reverse ("!open " ++ p) }
    com -> case filter (isPrefixOf com) commands of
             [] -> return st
             (x:_) -> if com == x
                      then let (Just i) = elemIndex com commands
                           in return st { command = reverse
                                          (commands !! ((i+1) `mod` (length commands)))
                                        }
                      else return st { command = reverse x }

fillPath :: FilePath -> IO FilePath
fillPath path = do
  let dir = dropFileName path
      file = takeFileName path
  p <- doesPathExist dir
  suggestions <- if p then getDirectoryContents dir
                 else do d <- getCurrentDirectory
                         getDirectoryContents d
  if null suggestions then return path
    else
    if null file then return . (dir++) . head $ suggestions
    else do
      already <- doesPathExist path
      if already then
        let (Just i) = elemIndex file suggestions
        in return . (dir++) $ suggestions !! ((i+1) `mod` (length suggestions))
        else
        let fill = filter (isPrefixOf file) suggestions
        in if null fill
           then return path
           else return . (dir++) . head $ fill
