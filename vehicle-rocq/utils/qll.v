From Stdlib Require Import String.
From mathcomp Require Import all_boot all_algebra interval_inference reals tensor.

Declare Scope qll_scope.
Delimit Scope qll_scope with qll.

Section QLLDSL.

Context {R : realType}.
Local Open Scope ring_scope.

Inductive term {k : nat} {ds : k.-tuple {posnum nat}} :=
| app: forall {l : nat} {us : l.-tuple {posnum nat}},
    ('nT[R]_(us) -> 'nT[R]_(ds)) -> @term _ us -> term
| add: @term _ ds -> @term _ ds -> term
| div: @term _ ds -> @term _ ds -> term
| mul: @term _ ds -> @term _ ds -> term
| neg: @term _ ds -> term
| index: forall {d}, @term _ [tuple of d :: ds] -> 'I_d%:num -> term
| const: R -> term
| var: string -> term.

Inductive lin_ineq :=
| le: forall {k} {ds : k.-tuple {posnum nat}}, @term k ds -> @term k ds -> lin_ineq
| lt: forall {k} {ds : k.-tuple {posnum nat}}, @term k ds -> @term k ds -> lin_ineq
| eq: forall {k} {ds : k.-tuple {posnum nat}}, @term k ds -> @term k ds -> lin_ineq.

Inductive formula :=
| atom: lin_ineq -> formula
| ftrue: formula
| ffalse: formula
| fnot: formula -> formula
| fand: formula -> formula -> formula
| for_: formula -> formula -> formula
| fimp: formula -> formula -> formula
| fforall: forall {k : nat} {ds : k.-tuple {posnum nat}}, string -> formula -> formula
| fexists: forall {k : nat} {ds : k.-tuple {posnum nat}}, string -> formula -> formula
| fforall_idx: forall {n : nat}, ('I_n -> formula) -> formula
| fexists_idx: forall {n : nat}, ('I_n -> formula) -> formula.

End QLLDSL.

Coercion atom : lin_ineq >-> formula.

Notation "- x" := (neg x) : qll_scope.
Notation "x / y" := (div x y) : qll_scope.
Notation "x + y" := (add x y) : qll_scope.
Notation "x * y" := (mul x y) : qll_scope.
Notation "x - y" := (add x (neg y)) : qll_scope.

Notation "x < y" := (lt x y) : qll_scope.
Notation "x <= y" := (le x y) : qll_scope.
Notation "x == y" := (eq x y) : qll_scope.
Notation "x < y :> t" := (@lt _ _ t x y) : qll_scope.
Notation "x <= y :> t" := (@le _ _ t x y) : qll_scope.
Notation "x == y :> t" := (@eq _ _ t x y) : qll_scope.

Notation "x %:V" := (var x) (at level 2, left associativity, format "x %:V") : qll_scope.
Notation "x %:C" := (const x) (at level 2, left associativity, format "x %:C") : qll_scope.

Notation "~ A" := (fnot A) : qll_scope.
Notation "A /\ B" := (fand A B) : qll_scope.
Notation "A \/ B" := (for_ A B) : qll_scope.
Notation "A ==> B" := (fimp A B) (at level 90, right associativity) : qll_scope.
