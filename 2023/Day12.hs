module Day12 (day12) where

-- only finished the first part, tried to solve the second part, kept having trouble,
-- discovered that glguy's solution just doesn't work for me (not enough memory),
-- and then mistakenly deleted the first part's work, too

day12 :: String -> IO ()
day12 input = do
    let contents = lines input
    putStrLn $ unlines contents
