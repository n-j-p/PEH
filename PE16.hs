n :: Integer
n = 2^1000

ctot :: Integer
ctot = 0

mymod :: Integer -> Integer -> Integer
mymod x y = mod x y

divmod :: Integer -> Integer -> (Integer, Integer)
divmod x y = (a, b) where
    a = mod x y
    b = x `div` y

digsum :: Integer -> Integer
digsum 0 = 0
digsum x = fst (divmod x 10) + digsum (snd (divmod x 10))

main = do
    putStrLn $ show (digsum n)
