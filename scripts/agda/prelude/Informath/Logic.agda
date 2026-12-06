{-# OPTIONS --prop #-}
-- The logic of Informath's base constants in Agda, for Agda developments
-- that agda-export.py exports to Informath's Dedukti (mapping.tsv): the
-- propositions are Agda's Prop, the connectives and quantifiers are those of
-- share/baseconstants.dk, and the rules of natural deduction are those of
-- share/nd.dk, with the propositions implicit. Proofs are terms: an
-- implication and a universal statement are Agda's function types, proved by
-- lambdas and used by application; the other connectives by their rules.
--
--     open import Informath.Logic
module Informath.Logic where

open import Agda.Builtin.Nat public using (Nat; zero; suc; _+_; _*_; _-_)

infixr 2 _∨_
infixr 3 _∧_
infix 1 _⇔_
infix 4 _≡_ _≤_ _<_
infix 5 ¬_

-- the propositions (baseconstants.dk: false, and, or, not, iff, exists, Eqt)

postulate
  ⊥ : Prop
  _∧_ : Prop → Prop → Prop
  _∨_ : Prop → Prop → Prop
  _⇔_ : Prop → Prop → Prop
  Exists : (A : Set) → (A → Prop) → Prop
  _≡_ : {A : Set} → A → A → Prop

¬_ : Prop → Prop
¬ A = A → ⊥

syntax Exists A (λ x → B) = ∃[ x ∈ A ] B

-- the rules of natural deduction (nd.dk); → and ∀ are Agda's own

postulate
  falseE : {C : Prop} → ⊥ → C
  andI : {A B : Prop} → A → B → A ∧ B
  andEl : {A B : Prop} → A ∧ B → A
  andEr : {A B : Prop} → A ∧ B → B
  orIl : {A B : Prop} → A → A ∨ B
  orIr : {A B : Prop} → B → A ∨ B
  orE : {A B C : Prop} → A ∨ B → (A → C) → (B → C) → C
  existsI : {A : Set} {B : A → Prop} → (a : A) → B a → Exists A B
  existsE : {A : Set} {B : A → Prop} {C : Prop} → Exists A B → ((x : A) → B x → C) → C
  iffI : {A B : Prop} → (A → B) → (B → A) → A ⇔ B
  iffEl : {A B : Prop} → A ⇔ B → A → B
  iffEr : {A B : Prop} → A ⇔ B → B → A

-- classical logic: reductio ad absurdum, and the excluded middle

postulate
  raa : {A : Prop} → (¬ A → ⊥) → A
  em : (A : Prop) → A ∨ ¬ A

-- equality

postulate
  refl : {A : Set} {x : A} → x ≡ x
  sym : {A : Set} {x y : A} → x ≡ y → y ≡ x
  trans : {A : Set} {x y z : A} → x ≡ y → y ≡ z → x ≡ z
  cong : {A B : Set} (f : A → B) {x y : A} → x ≡ y → f x ≡ f y
  subst : {A : Set} (P : A → Prop) {x y : A} → x ≡ y → P x → P y

-- the natural numbers (Agda.Builtin.Nat): order and induction

postulate
  _≤_ : Nat → Nat → Prop
  _<_ : Nat → Nat → Prop

natInd : (P : Nat → Prop) → P zero → ((n : Nat) → P n → P (suc n)) → (n : Nat) → P n
natInd P z s zero = z
natInd P z s (suc n) = s n (natInd P z s n)
