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


_−_ : ℕ → ℕ → ℕ
zero − n = zero
suc m − zero = suc m
suc m − suc n = m − n

minus-example : 7 − 3 ≡ 4
minus-example =
  begin
    7 − 3
  ≡⟨⟩
    6 − 2
  ≡⟨⟩
    5 − 1
  ≡⟨⟩
    4 − 0
  ≡⟨⟩
    4
  ∎


_*_ : ℕ → ℕ → ℕ
zero    * n  =  zero
(suc m) * n  =  n + (m * n)

*-example : 3 * 4 ≡ 12
*-example =
  begin
    3 * 4
  ≡⟨⟩
    4 + (2 * 4)
  ≡⟨⟩
    4 + (4 + (1 * 4))
  ≡⟨⟩
    4 + (4 + (4 + (0 * 4)))
  ≡⟨⟩
    4 + (4 + (4 + 0))
  ≡⟨⟩
    12
  ∎


_^_ : ℕ → ℕ → ℕ
m ^ zero = 1
m ^ suc n = m * (m ^ n)

^-example : 3 ^ 4 ≡ 81
^-example =
  begin
    3 ^ 4
  ≡⟨⟩
    3 * (3 ^ 3)
  ≡⟨⟩
    3 * (3 * (3 ^ 2))
  ≡⟨⟩
    3 * (3 * (3 * (3 ^ 1)))
  ≡⟨⟩
    3 * (3 * (3 * (3 * (3 ^ 0))))
  ≡⟨⟩
    3 * (3 * (3 * (3 * 1)))
  ≡⟨⟩
    81
  ∎


_∸_ : ℕ → ℕ → ℕ
m     ∸ zero   =  m
zero  ∸ suc n  =  zero
suc m ∸ suc n  =  m ∸ n

∸-example₁ : 5 ∸ 3 ≡ 2
∸-example₁ =
  begin
    5 ∸ 3
  ≡⟨⟩
    4 ∸ 2
  ≡⟨⟩
    3 ∸ 1
  ≡⟨⟩
    2 ∸ 0
  ≡⟨⟩
    2
  ∎

∸-example₂ : 3 ∸ 5 ≡ 0
∸-example₂ =
  begin
    3 ∸ 5
  ≡⟨⟩
    2 ∸ 4
  ≡⟨⟩
    1 ∸ 3
  ≡⟨⟩
    0 ∸ 2
  ≡⟨⟩
    0
  ∎


-- Division
{-
Здесь:
- fuel — ограничение количества рекурсивных вызовов.
- m — текущее делимое.
- n — делитель.
- acc — накопленный результат деления.
fuel нужен, чтобы Agda могла проверить завершение рекурсии.
-}

data Bool : Set where
  true  : Bool
  false : Bool

_<_ : ℕ → ℕ → Bool
zero  < zero  = false
zero  < suc n = true
suc m < zero  = false
suc m < suc n = m < n

div-helper : ℕ → ℕ → ℕ → ℕ → ℕ
div-helper fuel m zero acc = zero
div-helper zero m (suc n) acc = acc
div-helper (suc fuel) m (suc n) acc with m < suc n
... | true  = acc
... | false = div-helper fuel (m ∸ suc n) (suc n) (suc acc)

_/_ : ℕ → ℕ → ℕ
m / n = div-helper m m n zero

division-example₁ : 8 / 2 ≡ 4
division-example₁ = refl

division-example₂ : 9 / 2 ≡ 4
division-example₂ = refl

division-example₃ : 7 / 3 ≡ 2
division-example₃ = refl