import Variation
import Data.List (sort)
import Control.Monad (unless)

main = do
  let hs = [(1,'a'),(4,'b')]
      run m = sort (map fst (editG m 2 hs [0,4]))
      check name b = unless b (error name)
  check "rotate" (run neutral{rotationG=2} == [3,6])
  check "binary" (run neutral{doubles=1} == [1/2,2,17/2,10])
  check "borrow" (run neutral{relation=Borrow} == [0,1,4])
  check "align" (run neutral{relation=Align} == [0,4])
  check "avoid" (run neutral{relation=Avoid} == [1])
  check "density" (null (run neutral{densityG=0}) && length (run neutral{densityG=2}) == 16)
  check "seed" (run neutral{variationG=1} /= run neutral{variationG=1,seedG=9})
  check "silent" (null (editG neutral{relation=Borrow} 1 [] [4]))
  putStrLn "PASS effects"
