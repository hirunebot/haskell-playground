lucky 7 = "you are lucky"
lucky x = "you are not lucky"

factorial 0 = 1
factorial n = n * factorial (n-1)

addVectors (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

bmiTell bmi
  | bmi <= 18.5 = "too thin"
  | bmi <= 25.0 = "medium"
  | bmi <= 30.0 = "too fat"
  | otherwise = "ultimately fat"

max' a b 
  | a <= b = b
  | otherwise = a

bmiTell' weight height
  | bmi <= 18.5 = "too thin"
  | bmi <= 25.0 = "medium"
  | bmi <= 30.0 = "too fat"
  | otherwise = "ultimately fat"
  where bmi = weight / height ^ 2

calcBmis xs = [bmi w h | (w, h)<-xs]
  where bmi weight height = weight / height ^ 2

calcBmis' xs = [bmi w h | (w, h)<-xs, let bmi w h = w / h ^ 2]

maximum' [] = error "maximum of wmpty list"
maximum' [x] = x
maximum' (x:xs) = max x (maximum' xs)

replicate' n x
  | n <= 0 = []
  | otherwise = x : replicate' (n-1) x

take' n _
  | n <= 0 = []
take' _ [] = []
take' n (x:xs) = x : take' (n-1) xs

reverse' [] = []
reverse' (x:xs) = reverse' xs ++ [x]

repeat' x = x : repeat' x

zip' [] _ = []
zip' _ [] = []
zip' (x:xs) (y:ys) = (x,y) : zip' xs ys 

elem' a [] = False
elem' a (x:xs)
  | a == x = True
  | otherwise = elem' a xs

quickSort [] = []
quickSort (x:xs) =
  let smallerArray = [y | y<-xs, y <= x]
      biggerArray = [y | y<-xs, y > x]
  in quickSort smallerArray ++ [x] ++ quickSort biggerArray

zipWith' _ [] _ = []
zipWith' _ _ [] = []
zipWith' f (x:xs) (y:ys) = f x y : zipWith' f xs ys

map' _ [] = []
map' f (x:xs) = f x : map f xs

map'' _ [] = []
map'' f xs = foldr (/x acc -> f x : acc) [] xs

filter _ [] = []
filter' f (x:xs)
  | f x = x : filter' f xs
  | otherwise = filter' f xs















