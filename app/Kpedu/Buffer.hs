{-# LANGUAGE OverloadedStrings #-}
module Kpedu.Buffer where

import Data.Text (Text)
import qualified Data.Text as T

-- | Size limit on undo history
undoLimit :: Int
undoLimit = 500

type Col = Int -- todo: max goal
type FSZipper = ([FilePath],[FilePath])
type History = ([TextZipper],[TextZipper])

data TextZipper = TextZipper ([Text], [Text]) Col
  deriving (Show)

data Buffer = TextFile { textZipper :: TextZipper
                       , filePath :: String
                       , unsaved :: Bool
                       , history :: History
                       }
            | Folder { fsZipper :: FSZipper
                     , folderPath :: String
                     }
            | Tutorial
            deriving (Show)

-- Text file
applyChange :: Buffer -> (TextZipper -> TextZipper) -> Bool -> Buffer
applyChange (TextFile zip p unsav (undo,redo)) f modify =
  let newZip = f zip
  in if modify
     then if length undo > undoLimit then TextFile newZip p True (zip:init undo,[])
            else TextFile newZip p True (zip:undo,[])
     else TextFile newZip p unsav (undo,redo)

undoChange :: Buffer -> Buffer
undoChange (TextFile zip p _ (undo:us,redo)) = TextFile undo p True (us,zip:redo)
undoChange (TextFile zip p unsav ([],redo)) = TextFile zip p unsav ([],redo)

redoChange :: Buffer -> Buffer
redoChange (TextFile zip p _ (undo,redo:rs)) = TextFile redo p True (zip:undo,rs)
redoChange (TextFile zip p unsav (undo,[])) = TextFile zip p unsav (undo,[])

-- Text zipper
initTextZipper :: String -> TextZipper
initTextZipper t = TextZipper ([], T.lines . T.pack $ t) 0

colForward :: TextZipper -> TextZipper
colForward (TextZipper (xs,ys) r) = let len = case ys of (y:_) -> T.length y
                                                         [] -> 0
                                    in TextZipper (xs,ys) (min (r+1) len)

colBack :: TextZipper -> TextZipper
colBack (TextZipper p r) = TextZipper p (max 0 (r-1))

lineDown :: TextZipper -> TextZipper
lineDown (TextZipper (ctx, xs) r) =
  let len = case drop 1 xs of (x:_) -> T.length x
                              [] -> 0
  in TextZipper ((addHead xs ctx), (drop 1 xs)) (min r len)

lineUp :: TextZipper -> TextZipper
lineUp (TextZipper (ctx, xs) r) =
  let len = case take 1 ctx of (x:_) -> T.length x
                               [] -> 0
  in TextZipper ((drop 1 ctx), (addHead ctx xs)) (min r len)

lineBeg :: TextZipper -> TextZipper
lineBeg (TextZipper p _) = TextZipper p 0

lineEnd :: TextZipper -> TextZipper
lineEnd (TextZipper (ctx, (x:xs)) _) = TextZipper (ctx, (x:xs)) (T.length x)
lineEnd (TextZipper p r) = TextZipper p r

bottom :: TextZipper -> TextZipper
bottom (TextZipper (ctx, xs) _) = TextZipper (reverse xs ++ ctx, []) 0

top :: TextZipper -> TextZipper
top (TextZipper (ctx, xs) _) = TextZipper ([], reverse ctx ++ xs) 0

insertChar :: Char -> TextZipper -> TextZipper
insertChar '\n' (TextZipper (ctx, (x:xs)) r) =
  let lineBeg = T.take r x
      lineEnd = T.drop r x
  in TextZipper (lineBeg : ctx, lineEnd:xs) 0
insertChar c (TextZipper (ctx, []) r) = TextZipper (ctx, [T.singleton c]) r
insertChar c (TextZipper (ctx, (x:xs)) r) =
  TextZipper (ctx, ((T.snoc (T.take r x) c) `T.append` T.drop r x) : xs) (r+1)

deleteChar :: TextZipper -> TextZipper
deleteChar (TextZipper (ctx, []) r) = TextZipper (ctx, []) r
deleteChar (TextZipper (ctx, ("":xs)) r) = TextZipper (ctx, xs) r
deleteChar (TextZipper (ctx, (x:xs)) r)
  | r >= T.length x && (not . null $ xs) =
    TextZipper (ctx, x `T.append` head xs : tail xs) r
  | otherwise = TextZipper (ctx, ((T.take r x) `T.append` T.drop (r+1) x) : xs) r

deleteCharBack :: TextZipper -> TextZipper
deleteCharBack (TextZipper (ctx, []) r) = TextZipper (ctx, []) r
deleteCharBack (TextZipper (ctx, ("":xs)) r) = TextZipper (ctx, xs) r
deleteCharBack (TextZipper ((c:ctx), (x:xs)) 0) =
  let (TextZipper (ctx2, x2:xs2) _) = lineUp (TextZipper (c `T.append` x : ctx, xs) 0)
  in TextZipper (ctx2, (x2:xs2)) (T.length c)
deleteCharBack (TextZipper (ctx, (x:xs)) r) =
  TextZipper (ctx, ((T.take (r-1) x) `T.append` T.drop r x) : xs) (max 0 (r-1))

deleteLine :: TextZipper -> TextZipper
deleteLine (TextZipper (ctx, ("":xs)) r) = deleteChar (TextZipper (ctx, ("":xs)) r)
deleteLine (TextZipper (ctx, (x:xs)) r) = TextZipper (ctx, (T.take r x) : xs) r
deleteLine (TextZipper ([], []) r) = TextZipper ([],[]) r

addHead :: [a] -> [a] -> [a]
addHead [] ys = ys
addHead (x:_) ys = x:ys

-- Filesystem
fszUp :: FSZipper -> FSZipper
fszUp (x:xs,ys) = ((xs), x:ys)
fszUp ([],ys) = ([], ys)

fszDown :: FSZipper -> FSZipper
fszDown (xs,y:ys) = ((y:xs), ys)
fszDown (xs,[]) = (xs, [])
