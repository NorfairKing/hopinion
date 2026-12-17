module BadLocalBinding where

-- A local binding by the same name is reported too: the rule reads names, and
-- which function a name refers to takes the compiler.
render :: (Int -> String) -> Int -> String
render show n = show n
