module Main where
import System.IO (
    hGetChar, 
    hSetEcho,
    hSetBuffering, 
    stdin, 
    BufferMode( NoBuffering )
    )
import System.Console.ANSI (clearScreen)


-- App's domain (the state the app must keep track of)
data Domain = Domain String
    deriving (Show)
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

isBackSpace :: Char -> Bool
isBackSpace = (== '\DEL') 

dropTail :: [a] -> [a]
dropTail a = take (length a - 1) a

dispatch :: Domain -> [Event] -> Domain
dispatch d [] = d
dispatch (Domain d) [EventKeyPress c]
    | isBackSpace c = Domain (dropTail d)
    | otherwise     = Domain (d ++ [c])
dispatch _ [EventExit] = Domain "Exiting..."
dispatch _ [EventSave] = Domain "Saving..."
dispatch d _ = d

-- Event Loop
loop :: Domain -> IO b
loop d = 
    do 
        
        clearScreen
        print d

        c <- hGetChar stdin
        let event = getEvent c
        let d' = dispatch d event

        loop d'

main :: IO ()
main = 
    do
        hSetBuffering stdin NoBuffering
        hSetEcho stdin False
        loop (Domain "")
    --run (Domain "") [] 

