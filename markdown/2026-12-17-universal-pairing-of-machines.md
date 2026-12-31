---
author: Solomon Bothwell
title: Universal Pairing of Machines
---

> An Ay\^B Mealy Machine is the \'universal thing\' that interacts with
> a By\^A Moore Machine. It\'s the universal thing that can be put
> together with a By\^A Moore Machine. They\'re not just two different
> definitions, they are dual in a certain sense.
>
> -- David Spivak

Mealy is the universal thing that interacts with Moore. That means three
things, which we can prove:

1.  A Moore machine and a Mealy machine can be put together into a
    closed system.
2.  Any other machine that can interact with a Moore can be translated
    into a Mealy without changing it\'s behavior.
3.  That translation is unique.

NOTE: A literate Agda file is available
[here](https://github.com/cofree-coffee/poly/blob/main/src/Notebook/UniversalPairing.lagda.md).

## Moore and Mealy

In the library we define
[Mealy](https://github.com/cofree-coffee/poly/blob/main/src/Poly/Machine/Mealy.agda#L18-L19)
as a lens `(S × I) y^ S ⇒ O y^ ⊤`.

There is an isomorphic
[tensor](https://github.com/cofree-coffee/poly/blob/main/src/Poly/Monoidal/Tensor.agda#L18-L21)
form:

``` agda
mealy-iso : ∀{S I O : Type} → Mealy S I O ≃ (S y^ S ⊗ I y^ ⊤ ⇒ O y^ ⊤)
mealy-iso .fst mealy .map-base base = mealy .map-base base
mealy-iso .fst mealy .map-fiber base tt = mealy .map-fiber base tt , tt
mealy-iso .snd =
  is-iso→is-equiv
    (iso
      (λ lens → record { map-base = λ base → lens .map-base base ; map-fiber = λ { base tt → lens .map-fiber base tt .fst }})
      (λ lens → ⇒-path refl refl)
      (λ lens → ⇒-path refl refl)
    )
```

A Mealy machine can also be encoded using [internal
hom](https://github.com/cofree-coffee/poly/blob/main/src/Poly/Closed/Hom.agda#L12-L14)
as `S y^ S ⇒ [ O y^ ⊤ , I y^ ⊤ ]`:

``` agda
mealy-bracket : ∀{S I O : Type} → (S y^ S ⊗ I y^ ⊤ ⇒ O y^ ⊤) ≃ (S y^ S ⇒ [ I y^ ⊤ , O y^ ⊤ ])
mealy-bracket = curry-equiv
```

In the library we define
[Moore](https://github.com/cofree-coffee/poly/blob/main/src/Poly/Machine/Moore.agda#L20-L21)
as a lens `S y^ S ⇒ O y^ I`.

Here we use the internal hom representation which is isomorphic:

``` agda
moore-iso : ∀{S I O : Type} → Moore S I O ≃ (S y^ S  ⇒  O y^ ⊤ ⊗ [ I y^ ⊤ , y ])
moore-iso .fst moore .map-base base = (moore .map-base base) , record { map-base = λ _ → tt ; map-fiber = λ _ _ → tt }
moore-iso .fst moore .map-fiber base (_ , i , _) = moore .map-fiber base i
moore-iso .snd =
  is-iso→is-equiv
    (iso
      (λ lens → record { map-base = λ s → lens .map-base s .fst ; map-fiber = λ s i → lens .map-fiber s (tt , (i , tt)) })
      (λ lens → ⇒-path (funext λ s → Σ-pathp refl (⇒-path refl refl)) refl)
      (λ lens → ⇒-path refl refl)
    )
```

We can derive the Mealy interface by bracketing Moore interface (`Oy^I`)
with `y`:

``` agda
moore-dual : ∀{I O : Type} → [ O y^ I , y ] ≅ₚ [ O y^ ⊤ , I y^ ⊤ ]
moore-dual .fwd .map-base Oy^I⇒Y .map-base o = Oy^I⇒Y .map-fiber o tt
moore-dual .fwd .map-base Oy^I⇒Y .map-fiber o fib = tt
moore-dual .fwd .map-fiber Oy^I⇒Y (o , fib) = o , tt
moore-dual .bwd .map-base Oy^⊤⇒Iy^⊤ .map-base o = tt
moore-dual .bwd .map-base Oy^⊤⇒Iy^⊤ .map-fiber o x = Oy^⊤⇒Iy^⊤ .map-base o
moore-dual .bwd .map-fiber Oy^⊤⇒Iy^⊤ (o , tt) = o , tt
moore-dual .fwd-bwd = ⇒-path (funext λ x → ⇒-path refl refl) refl
moore-dual .bwd-fwd = ⇒-path (funext λ x → ⇒-path refl refl) refl
```

### They can be put together

``` agda
pairₘ
  : ∀{S T I O : Type}
  → Moore S I O
  → (mealy : T y^ T ⇒ [ O y^ ⊤ , I y^ ⊤ ])
  → S y^ S ⊗ T y^ T ⇒ y
pairₘ moore mealy = moore ⊗⇒ mealy ⨟ₚ ⊗-swap ⨟ₚ ⊗-first (moore-dual .bwd) ⨟ₚ applyₚ
```

One step of the closed loop feeds each machine the other\'s output:

``` agda
pair-step
  : ∀ {S T I O : Type}
  → (moore : Moore S I O)
  → (mealy : T y^ T ⇒ [ O y^ ⊤ , I y^ ⊤ ])
  → (s : S) → (t : T)
  → let o = moore .map-base s
        i = mealy .map-base t .map-base o
    in pairₘ moore mealy .map-fiber (s , t) tt ≡ (moore .map-fiber s i , mealy .map-fiber t (o , tt))
pair-step moore mealy s t = refl
```

### Any other machine translates into a Mealy

Any machine `Sy^S ⇒ X` that can be paired with a Moore can be mapped to
a Mealy:

``` agda
to-mealy : ∀{I O : Type} {X : Poly} → (g : X ⊗ O y^ I ⇒ y) → X ⇒ [ O y^ ⊤ , I y^ ⊤ ]
to-mealy g = curryₚ g ⨟ₚ moore-dual .fwd

machine-to-mealy
  : ∀ {S I O : Type} {X : Poly}
  → (machine : S y^ S ⇒ X)
  → (pairing : X ⊗ O y^ I ⇒ y)
  → S y^ S ⇒ [ O y^ ⊤ , I y^ ⊤ ]
machine-to-mealy machine pairing = machine ⨟ₚ to-mealy pairing
```

The behavior of the translated machine is consistent with its original
version:

``` agda
machine-to-mealy-behavior
  : ∀ {S I O : Type} {X : Poly}
  → (machine : S y^ S ⇒ X)
  → (pairing : X ⊗ O y^ I ⇒ y)
  → ⊗-first machine ⨟ₚ pairing ≡ ⊗-first (machine-to-mealy machine pairing ⨟ₚ moore-dual .bwd) ⨟ₚ applyₚ
machine-to-mealy-behavior machine pairing = ⇒-path refl refl
```

### The translation is unique

There is one unique Mealy Machine that behaves like the original
machine.

``` agda
from-mealy : ∀{I O : Type} {X : Poly} → (h : X ⇒ [ O y^ ⊤ , I y^ ⊤ ]) → X ⊗ O y^ I ⇒ y
from-mealy h .map-base (X-base , o) = tt
from-mealy h .map-fiber (X-base , o) tt = h .map-fiber X-base (o , tt) ,  h .map-base X-base .map-base o

to-mealy-from-mealy
  : ∀{I O : Type} {X : Poly}
  → (h : X ⇒ [ O y^ ⊤ , I y^ ⊤ ])
  → h ≡ to-mealy (from-mealy h)
to-mealy-from-mealy h = ⇒-path (funext (λ x → ⇒-path refl refl)) refl

to-mealy-natural
  : ∀ {S I O : Type} {X : Poly}
  → (machine : S y^ S ⇒ X)
  → (pairing : X ⊗ O y^ I ⇒ y)
  → to-mealy (⊗-first machine ⨟ₚ pairing) ≡ machine-to-mealy machine pairing
to-mealy-natural machine pairing = ⇒-path (funext λ x → ⇒-path refl refl) refl

machine-to-mealy-unique
  : ∀ {S I O : Type} {X : Poly}
  → (machine : S y^ S ⇒ X)
  → (pairing : X ⊗ O y^ I ⇒ y)
  → (mealy : S y^ S ⇒ [ O y^ ⊤ , I y^ ⊤ ])
  → ⊗-first machine ⨟ₚ pairing ≡ from-mealy mealy
  → mealy ≡ machine-to-mealy machine pairing
machine-to-mealy-unique machine pairing mealy prf =
  to-mealy-from-mealy mealy ∙ sym (ap (λ x → to-mealy x) prf) ∙ to-mealy-natural machine pairing
```
