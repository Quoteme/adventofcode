mass :: (Integral a) => a -> a
mass x = floor (fromIntegral(x)/3) -2

fueloffuel x
    | mass x > 0 = mass x +fueloffuel(mass x)
    | otherwise = mass x

main = do
    input <- readFile "day01_input.txt"
    let numbers = map read (lines input) :: [Integer]
    let antwort1 = sum $ map mass numbers
    print "aufgabe 1"
    print $ antwort1
    print "aufgabe 2"
    print $ fueloffuel antwort1 + antwort1
