module Main where
import System.IO (
    hGetChar, 
    hSetEcho,
    hSetBuffering, 
    stdin, 
    BufferMode( NoBuffering )
    )

import Utils (isBackSpace, dropLast )
import Graphics.Vty.CrossPlatform (mkVty)
import Graphics.Vty.Config (defaultConfig)


-- IDEA:
-- turn file editing into an extension
-- abstract away buffers and other 'building blocks' into an API
-- so editor becomes modular
-- TODO:
-- implement internal:
-- [] buffer
-- [] events
-- [] actions
-- implement API:
-- [] tab
-- [] extensions

-- App's domain (the state the app must keep track of)
type Domain = String
domainInit :: Domain
domainInit = ""
-- User Generated events (actions)
data Event = 
      EventKeyPress Char
    | EventSave
    | EventExit
-- Domain update function (mutate state wrt to an event, action handlers)
getEvent :: Char -> [Event] 
getEvent c =
    case c of
        '1' -> [EventExit] 
        '2' -> [EventSave] 
        _  ->  [EventKeyPress c]


dispatch :: Domain -> [Event] -> Domain
dispatch d [] = d
dispatch d [EventKeyPress c]
    | isBackSpace c    = dropLast d
    | otherwise        = d ++ [c]
dispatch _ [EventExit] = "Exiting..."
dispatch _ [EventSave] = "Saving..."
dispatch d _ = d

-- Event Loop
loop :: Domain -> IO b
loop d = 
    do 
        
        -- clearScreen
        print d

        c <- hGetChar stdin
        let event = getEvent c
        let d' = dispatch d event

        loop d'

main :: IO ()
main = 
    do
        vty <- mkVty defaultConfig 

        hSetBuffering stdin NoBuffering
        hSetEcho stdin False

        let d = domainInit
        loop d
    --run (Domain "") [] 

