module Boot where
data Boxed = Boxed Int
unbox :: Boxed -> Int
unbox (Boxed n) = n
