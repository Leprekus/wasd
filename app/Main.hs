module Main where
import System.IO (
    hGetChar, 
    hSetEcho,
    hSetBuffering, 
    stdin, 
    BufferMode( NoBuffering )
    )

import Utils (isBackSpace, dropLast )
import Control.Monad (forM_, unless)
import Graphics.Vty.CrossPlatform( mkVty )

import qualified Graphics.Vty as V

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
data Domain = Domain {
    text :: String,
    quit :: Bool,
    img  :: V.Image
}

domainInit :: Domain
domainInit = Domain { 
    text = "", 
    quit = False,
    img  = V.emptyImage
}

-- User Generated events (actions)
-- Domain update function (mutate state wrt to an event, action handlers)
-- Event Loop

eventCtrl :: V.Event -> Maybe Char
eventCtrl (V.EvKey (V.KChar c) [V.MCtrl]) = Just c 
eventCtrl _ = Nothing

eventKeyPress :: V.Event -> Maybe Char
eventKeyPress (V.EvKey (V.KChar c) []) = Just c
eventKeyPress _ = Nothing

eventBackspace :: V.Event -> Bool
eventBackspace = (==V.EvKey V.KBS [])

dispatch :: Domain -> V.Event -> Domain
dispatch d e
    | Just 'q'    <- eventCtrl e     = d { quit = True }
    | Just c      <- eventKeyPress e = d { text = text d ++ [c] }
    | eventBackspace e  = d { text = dropLast $ text d }
    | otherwise = d{ text = text d ++ show e }
    -- | otherwise   = d { quit = False }



eventCtrl' :: V.Event -> Bool
eventCtrl' = (==V.EvKey (V.KChar _) [V.MCtrl])
eventKeyPress' :: V.Event -> Bool
eventKeyPress' = (==V.EvKey (V.KChar _) [])
handle :: Domain -> V.Event -> Domain
handle d e
    | eventCtrl' e = dispatchCtrl e
    | otherwise   = d
loop :: Domain -> V.Vty -> IO ()
loop d v = 
    do 

        e <- V.nextEvent v
        let d' = dispatch d e
        let img' = renderText (text d')
        let outPic = V.picForImage img'
        V.update v outPic
        unless (quit d) $ loop d' v

main :: IO ()
main = 
    do
        let d = domainInit 
        v <- mkVty V.defaultConfig
        _ <- loop d v
        V.shutdown v
    --run (Domain "") [] 


data Buffer = Buffer {
    w     :: Int,
    h     :: Int,
    title :: String
}

bufferInit :: V.Vty -> String -> IO Buffer
bufferInit v s = do
    (w', h') <- V.displayBounds $ V.outputIface v
    let b = Buffer{ w = w', h = h', title = s }
    return b
    
tokenize :: String -> (Char -> Bool) -> [String]
tokenize [] _ = []
tokenize s p = case dropWhile p s of
    "" -> []
    s' -> w : tokenize s'' p
        where (w, s'') = break p s'
renderText :: String -> V.Image
renderText s =
  V.vertCat [ V.string V.defAttr line | line <- tokenize s (=='\n') ]

