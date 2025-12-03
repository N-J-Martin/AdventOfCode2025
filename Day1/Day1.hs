import Distribution.Simple.InstallDirs (defaultInstallDirs')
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

zerohitL :: Int -> Int -> Int -> Int
zerohitL n 0 0 = n + 1
zerohitL n d 0 = n 
zerohitL n 0 t = zerohitL (n+1) 99 (t-1)
zerohitL n d t = zerohitL n (d-1) (t-1)

zerohitR :: Int -> Int -> Int -> Int
zerohitR n 0 0 = n + 1
zerohitR n 0 t = zerohitR (n+1) 1 (t-1)
zerohitR n d 0 = n 
zerohitR n 99 t = zerohitR n 0 (t-1)
zerohitR n d t = zerohitR n (d+1) (t-1)
    
count2 :: [String] -> Int -> Int -> Int
count2 [] n d = n
count2 (a: as) n d | head a == 'L' = do 
                              let t = read (tail a)
                              let d' = mod (d - t ) 100
                              let z = zerohitL 0 (mod (d-1) 100) (t-1)
                                    

                              --if mod d' 100 == 0 then
                              --  count2 as (n+z+1) d'
                              --else  
                              count2 as (n+z) d'

                    | head a == 'R' = do 
                              let t = read (tail a)
                              let d' = mod (d + t) 100
                              let z = zerohitR 0 (mod (d+1) 100) (t-1) 
                            --if mod d' 100 == 0 then
                            --  count2 as (n+z+1) d'
                            --else `
                              count2 as (n+z) d'


run :: IO Int
run = do
    i <- input
    let l = lines i
    return (count2 l 0 50)