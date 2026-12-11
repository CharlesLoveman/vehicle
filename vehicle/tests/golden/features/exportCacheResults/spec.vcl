@network
f : Tensor Real [1] -> Tensor Real [1]

@property
verifiedProp : Bool
verifiedProp = forall x . [0] <= x <= [1] => f x ! 0 >= 0

@property
falsifiedProp : Bool
falsifiedProp = forall x . [0] <= x <= [1] => f x ! 0 <= 0

bounds : Vector Real 2
bounds = [0, 1]

@property
mixedMultiProp : Vector Bool 2
mixedMultiProp = foreach i . forall x . [0] <= x <= [1] => f x ! 0 >= bounds ! i
