input :: IO String
input  = readFile "Day1Input.txt"

counts :: [String] -> Int -> Int -> Int
counts [] n d = n
counts (a: as) n d | head a == 'L' = do 
                              let d' = mod (d - (read (tail a)) ) 100
                              if mod d' 100 == 0 then
                                counts as (n+1) d'
                              else  counts as n d'

                    | head a == 'R' = do 
                              let d' = mod (d + (read (tail a)) ) 100
                              if mod d' 100 == 0 then
                                counts as (n+1) d'
                              else  counts as n d'


    



run :: IO Int
run = do
    i <- input
    let l = lines i
    return (counts l 0 50)