module Kpedu.State where

import Kpedu.Buffer

data KpeduState = KpeduState {  buffer :: Buffer
                             ,  command :: String
                             ,  cmdMode :: Bool
                             ,  notice :: String
                             }

defaultState :: KpeduState
defaultState = KpeduState {  buffer = Tutorial
                          ,  command = ""
                          ,  cmdMode = False
                          ,  notice = "Welcome"
                          }
