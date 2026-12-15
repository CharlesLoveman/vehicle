@network
f : Tensor Real [2] -> Tensor Real [1]

scale : Real -> Real
scale x = (x + 1.0) / 2.0

validInput : Tensor Real [2] -> Bool
validInput x = forall i . -1.0 <= x ! i <= 1.0

@property
boundedOutput : Bool
boundedOutput = forall x . validInput x =>
  let y = f x ! 0 in
  -2.0 < scale y and scale y <= 2.0
