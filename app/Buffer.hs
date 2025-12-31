module Buffer where

data Buffer = Buffer {
    rows    :: Int,
    cols    :: Int,
    content :: String
}

bufferInit :: Int -> Int -> String -> Buffer
bufferInit r c s = Buffer { rows = r, cols = c, content = s }
