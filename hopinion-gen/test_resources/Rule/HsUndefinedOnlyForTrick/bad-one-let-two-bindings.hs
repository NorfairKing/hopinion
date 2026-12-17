module BadOneLetTwoBindings where

data Configuration = Configuration Int Bool String

-- The trick is allowed and the other binding is not, so there is one finding.
describe :: Configuration -> String
describe (Configuration n _ _) =
  let Configuration _ _ _ = undefined
      x = undefined
   in concat [show n, x]
