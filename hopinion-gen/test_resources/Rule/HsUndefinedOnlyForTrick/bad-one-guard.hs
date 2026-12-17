module BadOneGuard where

data Configuration = Configuration Int Bool String

-- One guard on the binding.
guarded :: ()
guarded =
  let Configuration _ _ _
        | True = undefined
   in ()
