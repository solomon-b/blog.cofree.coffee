---
author: Solomon Bothwell
title: Multistep Machines
---

In Poly we encode a Moore machine as a lens `S y^ S ⇒ O y^ I`. This
encodes one step.

To turn the crank and run the Moore we might write a function that
extracts the getter and setter from the lens and then calls them on a
series of inputs and the initial state.

``` agda
step-moore : ∀{S I O : Type} → I → S → S y^ S ⇒ O y^ I → (O × S)
step-moore i s moore = moore .map-base s , moore .map-fiber s i
```

But is there a way to get many steps out of a Moore machine using only
the structures of Poly?

The answer is yes using the `◁` monoidal product to compose polynomials
together.

NOTE: A literate Agda file is available
[here](https://github.com/cofree-coffee/poly/blob/main/src/Notebook/MultistepMachines.lagda.md).

## The `_◁_` monoidal product

``` agda
_◁'_ : Poly → Poly → Poly
(P ◁' Q) .Base = Σ[ p-base ∈ P .Base ] (P .Fiber p-base → Q .Base)
(P ◁' Q) .Fiber  (pbase , f) =  Σ[ pfib ∈ P .Fiber pbase ] Q .Fiber (f pfib)
```

`_◁_` says \"given a position in P, take a direction from that position
to a position in Q, then take a direction from that position in Q.\"

This is literally Haskell\'s Compose functor. In `P ◁ Q`, it substitutes
`Q` for `y` in `P`. For example `2y^2 ◁ 2y` is `2(2y)^2` or `8y^2`.

When viewed as a corolla forest, `P ◁ Q` grafts a corolla from `Q` onto
each direction of `P`. For example, with `2y^2 ◁ 2y` we get 8 trees.

``` example
|   |       |   |       |   |       |   |
0   0       0   1       1   0       1   1
 \ /         \ /         \ /         \ /
  0           0           0           0

|   |       |   |       |   |       |   |
0   0       0   1       1   0       1   1
 \ /         \ /         \ /         \ /
  1           1           1           1
```

This might sound like lens composition, eg
`(f : P ⇒ Q) → (g : Q ⇒ R) → P ⇒ R` however `◁` is working on
polynomials not lenses. It is joining the two polynomials together in a
sequential way.

## A multistep interaction

Moore machines are poly maps `Sy^S ⇒ Oy^I`. The co-domain polynomial
describes the machine\'s interface, where the position is the output and
the direction is the input.

If we were to apply `_ ◁ O y^ I` to the interface we would have
`Oy^I ◁ Oy^I`. We can interpret this in english as saying \"Given an
observation O₁, we pick an input I₁. Given that input I₁ we get an
observation O₂ and given that we pick an input I₂.\"

This is a description of a series of interactions with the moore
machine. Each additional application `_ ◁ O y^ I` describes an
additional round of interaction.

``` agda
two-round-interface : Type → Type → Poly
two-round-interface O I = O y^ I ◁ O y^ I

the-position : ∀{O I : Type} → two-round-interface O I .Base ≡ (Σ[ o ∈ O ] (I → O))
the-position = refl

the-direction : ∀{O I : Type} → two-round-interface O I .Fiber ≡ λ (o , f) → Σ[ i ∈ I ] I
the-direction = funext (λ x → refl)
```

Now if we make a machine whose interface is `O y^ I ◁ O y^ I` we get one
that runs for two steps of interaction.

``` agda
two-step-moore : ∀{S O I : Type} → S y^ S ⇒ O y^ I ◁ O y^ I → (S → O × (I → O)) × (S → I × I → S)
two-step-moore machine .fst = machine .map-base
two-step-moore machine .snd = machine .map-fiber
```

`(S → O × (I → O))` represents a two step observation. First produce an
observation `O` from `S` and then given an input `I` produces a second
observation `O`.

NOTE: The semantics of a moore machine demand that the `I` be used to
produce a new state `S` and take an observation from it. The type
`I → O` does not enforce this, but we will see later that this must be
the case given how we will build a multistep version of a machine.

`(S → I × I → S)` represents a two step transition. Given a state and
two inputs, run two state updates in a row.

## A chain of interactions

The next step is to build a multistep machine from an ordinary moore
machine.

``` agda
mk-two-step-moore : ∀{S O I : Type} → S y^ S ⇒ O y^ I → S y^ S ⇒ O y^ I ◁ O y^ I
mk-two-step-moore moore .map-base s = moore .map-base s , λ i → moore .map-base (moore .map-fiber s i)
mk-two-step-moore moore .map-fiber s (i₁ , i₂) = moore .map-fiber (moore .map-fiber s i₁) i₂
```

This is the lens promised in the last section. When taking the second
observation we update the state as an intermediate step.

More interaction steps means more applications of `_ ◁ O y^ I`. We can
build an interaction of `n` steps by folding over `Nat`:

``` agda
pow-◁ : Nat → Poly → Poly
pow-◁ zero p = y
pow-◁ (suc n) p = p ◁ pow-◁ n p
```

With `pow-◁` we can write an n-step machine:

``` agda
mk-n-step-moore : ∀{S O I : Type} → (n : Nat) → S y^ S ⇒ O y^ I → (pow-◁ n (S y^ S)) ⇒ (pow-◁ n (O y^ I))
mk-n-step-moore zero moore = idₚ
mk-n-step-moore (suc n) moore = ◁-bimap moore (mk-n-step-moore n moore)
```

If you look closely both the co-domain and the domain of the moore
machine have been `◁`\'d n times.

``` agda
mk-n-affects-domain : ∀{S O I : Type} → S y^ S ⇒ O y^ I → S y^ S ◁ S y^ S ◁ y ⇒ O y^ I ◁ O y^ I ◁ y
mk-n-affects-domain moore = mk-n-step-moore 2 moore
```

This might look wrong at first. Don\'t we want the domain to be
`S y^ S`?

Well it is true that the domain of a Moore machine is `S y^ S`, but here
we have a chain of interactions with a machine, and thus we need a
`S y^ S` in the domain to hold the state for each step of the `◁`
composed interface.

To bring the idea home we need a lens
`(n : Nat) → S y^ S ⇒ pow-◁ n (S y^ S)`. This will give us the domain we
expect for a Moore.

Let\'s try to build it.

``` agda
store-chain : ∀{S : Type} → (n : Nat) → S y^ S ⇒ pow-◁ n (S y^ S)
store-chain zero .map-base s = tt
store-chain zero .map-fiber s tt = s
store-chain (suc n) .map-base s₁ = s₁ , λ s₂ → store-chain n .map-base s₂
store-chain (suc n) .map-fiber s₁ (s₂ , rest) = store-chain n .map-fiber s₂ rest
```

In the `zero` case our codomain is `y` so the state stays constant. In
the `suc` case, the first store holds the current state and the next
store starts at the state it moves to.

## The store Comonoid

The comonoid for `store` gives us the following operations:

``` agda
store-counit : ∀{S : Type} → S y^ S ⇒ y
store-counit .map-base s = tt
store-counit .map-fiber s tt = s

store-comultiply : ∀{S : Type} → S y^ S ⇒ S y^ S ◁ S y^ S
store-comultiply .map-base s₁ = s₁ , λ s₂ → s₂
store-comultiply .map-fiber s₁ (s₂ , s₃) = s₃
```

`store-chain zero` is exactly `store-counit`. `store-chain (suc n)` is
`store-comultiply` followed by `store-chain n` applied to the right side
of the `◁`.

``` agda
store-chain' : ∀{S : Type} → (n : Nat) → S y^ S ⇒ pow-◁ n (S y^ S)
store-chain' zero = store-counit
store-chain' (suc n) = store-comultiply ⨟ₚ ◁-second (store-chain' n)

store-chain-equiv : ∀{S : Type} → (n : Nat) → store-chain' {S} n ≡ store-chain n
store-chain-equiv zero = ⇒-path (funext (λ x → refl)) (funext (λ x → refl))
store-chain-equiv (suc n) =
  ⇒-path
    (ap (λ lens → λ s → s , lens .map-base) (store-chain-equiv n))
    (λ i → λ s₁ (s₂ , rest) → store-chain-equiv n i .map-fiber s₂ rest)
```

## Generalization to any ◁ comonoid

We had written `store-chain` by hand to do what we needed for the store
polynomial (`S y^ S`). Now we have shown that it is equal to
`store-chain'` which is written entirely using the comonoid instance for
store.

This means we can re-write it to work generically for any comonoid on
the `◁` monoidal structure.

``` agda
chain : ∀{P : Poly} → Comonoid monoidal-structure-◁ P → (n : Nat) → P ⇒ pow-◁ n P
chain C zero = C .counit
chain C (suc n) = C .comultiply ⨟ₚ ◁-second (chain C n)
```

## Running a Moore machine

We can use `chain` (or `store-chain`) to write a lens that represents
the entire tree of possible executions of `n` steps for a Moore machine.

``` agda
chained-store : ∀{S O I : Type} → (n : Nat) → S y^ S ⇒ O y^ I → S y^ S ⇒ pow-◁ n (O y^ I)
chained-store {S} n moore = chain (store-comonoid {S}) n ⨟ₚ mk-n-step-moore n moore
```

`chained-store 2` is the same lens as `mk-two-step-moore`.

``` agda
chained-store-equiv
  : ∀{S O I : Type}
  → (moore : S y^ S ⇒ O y^ I)
  → chained-store 2 moore ⨟ₚ ◁-second (◁-unitor-r .fwd) ≡ mk-two-step-moore moore
chained-store-equiv moore = ⇒-path (funext (λ x → refl)) (funext (λ x → refl))
```

`chained-store` gives us the whole tree of possible outcomes for our
Moore machine. We can \"partially\" apply a series of inputs to it and
the outcome is the remainder of the tree from that position.

``` agda
counterₘ : Nat y^ Nat ⇒ Nat y^ ⊤
counterₘ .map-base s = s
counterₘ .map-fiber s tt =  suc s

chained-counter : (n : Nat) → Nat y^ Nat ⇒ pow-◁ n (Nat y^ ⊤)
chained-counter n = chained-store n counterₘ
```

To demonstrate we can build a tree of a particular depth then show the
tree after feeding in different numbers of inputs.

We will use a depth three tree of the counter. This tree has no
branching so it looks like the list `[0 , 1 , 2]`:

``` agda
depth-3-counter = chained-counter 3
```

With zero inputs we are at the initial observation `0` (and state as our
observation function is `id`) with the full tree remaining:

``` agda
zero-inputs : depth-3-counter .map-base 0 ≡ (0 , λ _ → 1 , λ _ → 2 ,  λ _ → tt)
zero-inputs = refl
```

With one input our observation is `1` and our remaining tree is
`2 ∷ []`:

``` agda
one-input : depth-3-counter .map-base 0 .snd tt ≡ (1 , λ _ → 2 ,  λ _ → tt)
one-input = refl
```

With two inputs our observation is `2` and our remaining tree is `[]`:

``` agda
two-input : depth-3-counter .map-base 0 .snd tt .snd tt ≡ (2 ,  λ _ → tt)
two-input = refl
```

We chose `counterₘ` because its tree has no branches. This makes it read
like a list, making it easier to enumerate.

The same construction works for a machine with more than one input. The
tree then has one branch for each input at each step.

A counter with a reset shows this. Its input is a `Bool`. On `true` it
adds one, and on `false` it resets to zero.

``` agda
resetₘ : Nat y^ Nat ⇒ Nat y^ Bool
resetₘ .map-base s = s
resetₘ .map-fiber s i = if i then suc s else 0

chained-reset : (n : Nat) → Nat y^ Nat ⇒ pow-◁ n (Nat y^ Bool)
chained-reset n = chained-store n resetₘ
```

Here is its depth three tree from `0`, with `t` and `f` for the two
inputs:

``` example
      0
    /   \
  t       f
  1       0
 / \     / \
t   f   t   f
2   0   1   0
```

The branches show up in the right projections, as the `if` expressions:

``` agda
reset-tree
  : chained-reset 3 .map-base 0
  ≡ (0 , λ i → (if i then 1 else 0) , λ j → (if j then suc (if i then 1 else 0) else 0) , λ _ → tt)
reset-tree = refl
```

Feeding in inputs walks one path through the tree:

``` agda
after-true-true : chained-reset 3 .map-base 0 .snd true .snd true ≡ (2 , λ _ → tt)
after-true-true = refl

after-true-false : chained-reset 3 .map-base 0 .snd true .snd false ≡ (0 , λ _ → tt)
after-true-false = refl

after-false-true : chained-reset 3 .map-base 0 .snd false .snd true ≡ (1 , λ _ → tt)
after-false-true = refl
```

## Dependent Machines

So far we have only shown Moore machines, which are lenses between
monomials. With the generalized `chain` function we can create run
functions for dependent machines, `Sy^S ⇒ P` for any `P`.

For example, a machine that can halt:

``` agda
moore-with-halt : Type → Type → Type → Type
moore-with-halt S I O = S y^ S ⇒ O y^ I + 𝟙
```

We will need to generalize `mk-n-step-moore` to work with any
polynomials and then replace `chained-store` with a version that works
with any polynomials, given a correct comonoid.

``` agda
mk-n-step : ∀{P Q : Poly} → (n : Nat) → P ⇒ Q → (pow-◁ n P) ⇒ (pow-◁ n Q)
mk-n-step zero moore = idₚ
mk-n-step (suc n) moore = ◁-bimap moore (mk-n-step n moore)

mk-n-step-equiv : ∀{S O I : Type} → (moore : S y^ S ⇒ O y^ I) → (n : Nat) → mk-n-step n moore ≡ mk-n-step-moore n moore
mk-n-step-equiv moore zero = ⇒-path (funext (λ x → refl)) (funext (λ a → refl))
mk-n-step-equiv moore (suc n) = ap (λ lens → ◁-bimap moore lens) (mk-n-step-equiv moore n)
```

``` agda
chained-lens : ∀{P Q : Poly} → Comonoid monoidal-structure-◁ P → (n : Nat) → P ⇒ Q → P ⇒ pow-◁ n Q
chained-lens C n moore = chain C n ⨟ₚ mk-n-step n moore
```

We can demonstrate this with a countdown machine. Every input decrements
the state until it reaches zero and halts.

``` agda
countdownₘ : Nat y^ Nat ⇒ Nat y^ ⊤ + 𝟙
countdownₘ .map-base zero = inr tt
countdownₘ .map-base (suc s) = inl (suc s)
countdownₘ .map-fiber (suc s) tt = s

chained-countdown : (n : Nat) → Nat y^ Nat ⇒ pow-◁ n (Nat y^ ⊤ + 𝟙)
chained-countdown n = chained-lens store-comonoid n countdownₘ
```

We can see that the observation from the tree switches from `inl` of a
number to `inr tt` when we hit 0 and that beyond that there are no
directions to take.

``` agda
example-tree : chained-countdown 4 .map-base 3 ≡ (inl 3 , λ _ → inl 2 , λ _ → inl 1 , λ _ → inr tt , (λ ()))
example-tree = refl
```

We can also see the observation midway through the countdown is `inl` of
a nat but at the end of the countdown is `inr tt`.

``` agda
example-mid-observation : chained-countdown 4 .map-base 3 .snd tt .snd tt .fst ≡ inl 1
example-mid-observation = refl

example-final-observation : chained-countdown 4 .map-base 3 .snd tt .snd tt .snd tt .fst ≡ inr tt
example-final-observation = refl
```

So the answer to our original question is, yes using
`Comonoid monoidal-structure-◁` we can construct the `chain` function
which allows us to sequence interactions not just with a Moore machine,
but with any lens out of a polynomial that has a `◁-comonoid` instance.
