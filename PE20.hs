factorial :: Integer -> Integer
factorial 0 = 1
factorial n = n * factorial (n-1)

digsum :: Integer -> Integer
digsum 0 = 0
digsum x = md + digsum dv where
    md = mod x 10
    dv = x `div` 10

main = do
    putStrLn $ show (digsum (factorial 100))
