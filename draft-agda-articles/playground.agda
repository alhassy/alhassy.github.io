open import Level
module playground where

Κ : ∀{ℓ} → Set ℓ → Set (suc zero ⊔ ℓ)
Κ X = {Y  :  Set} → (X → Y) → Y

[_] : ∀{ℓ}{X : Set ℓ} → X → Κ X
[ x ] = λ f → f x  

[|←] : ∀{ℓ ℓ′}{a : Set ℓ}{b : Set ℓ′} → (a → b) → Κ a → Κ b
[|←] f e = λ {c} g → e (λ x → g(f x))

infix -666 [|←]
syntax [|←] (\x → exp) e = [ exp ∣ x ← e ]

join : ∀{ℓ}{a : Set ℓ} → Κ(Κ a) → Κ a
join {a} = λ f g → f (λ h → h g)

[|←,←] : ∀{ℓa ℓb ℓc}{a : Set ℓa}{b : Set ℓb}{c : Set ℓc}
  → (f : b → c) → (g : Κ a → Κ b) → (e : Κ (Κ a)) → Κ c
[|←,←] = \{a b} f g e → join ([ (λ {y} → [ f x  ∣ x ← g (λ {yy} → z {yy} )   ]) ∣ z ← e ])
-- ie.,  ([ [ f x ∣ x ← g z ] ∣ z ← e ])
-- unpakcage e to get "K a"
-- apply g to get "K b"
-- unpackage to get "b"
-- apply f to get "c"
-- package to get "K c"

infix -666 [|←,←]
syntax [|←,←] (\ x → xexp) (\ z → zexp) e = [ xexp ∣ z ← e , x ← zexp ]

call/cc : ∀{ℓ ℓ′ ℓ′′}{a : Set ℓ}{b : Set ℓ′}{c : Set ℓ′′}
  → ((a → Κ b) → Κ a) → Κ a {?}
call/cc f = λ {c} g → f (λ a _ → {!g a!}) g

{-
(0)  x ← f  ; g x  ≡ λ k → f $ λ x → g x k
(1) callcc f = λ g → f (λ a _ → g a) g

Then,

   callcc $ λ k → do{x ← pre; y ← k x; po y}
≡ λ g → do{x ← pre; y ← (λ a _ → g a) x; po y}  g
≡ λ g → do{x ← pre; y ← (λ _ → g x); po y}  g
≡ λ g → do{x ← pre; λ q →  (λ _ → g x) (λ y → po y q)}  g
≡ λ g → do{x ← pre; λ q → g x}  g
≡ λ g → (λ p → pre (λ x → (λ q → g x) p))  g
≡ λ g → (λ p → pre (λ x → g x))  g
≡ λ g → (λ p → pre g)  g
≡ λ g → pre g
≡ pre

Hence whenever k is reached, the program exits there and then.

---
callcc :: ((a → Κ b) → Κ a) → Κ a
callcc f = λ g → f (λ a _ → g a) g

Given a method which takes an indexed continuation and returns a continuation,
we call it

---

Exception throwing example.

exceptional try handle 
  = callcc $ λ yes → do{err ← callcc (λ no → do{x ← try no; yes x}); handle err}


-}
