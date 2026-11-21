module equationalReasoning where

import Relation.Binary.PropositionalEquality as Eq
open Eq using (_≡_; refl)
open Eq.≡-Reasoning using (begin_; step-≡-∣; step-≡-⟩; _∎)
-- open import Data.Nat using (ℕ; _+_)

data ℕ : Set where
  zero : ℕ
  suc  : ℕ → ℕ

{-# BUILTIN NATURAL ℕ #-}

_+_ : ℕ → ℕ → ℕ
zero + n = n
(suc m) + n = suc (m + n)

+-example : 3 + 4 ≡ 7
+-example =
  begin
    3 + 4
  ≡⟨⟩
    2 + 5
  ≡⟨⟩
    1 + 6
  ≡⟨⟩
    0 + 7
  ≡⟨⟩
    7
  ∎