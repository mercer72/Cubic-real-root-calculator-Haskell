{-|
Module      : 1JC3-Assign1.Assign_1.hs
Copyright   :  (c) Curtis D'Alves 2022
License     :  GPL (see the LICENSE file)
Maintainer  :  none
Stability   :  experimental
Portability :  portable

Description:
  Assignment 1 -- McMaster CS 1JC3 2025.

  Modified by W. M. Farmer 13 September 2025.
-}
module Assign_1 where

-----------------------------------------------------------------------------------------------------------
-- INSTRUCTIONS              README!!!
-----------------------------------------------------------------------------------------------------------
-- 1) DO NOT DELETE/ALTER ANY CODE ABOVE THESE INSTRUCTIONS AND DO NOT ADD ANY IMPORTS
-- 2) DO NOT REMOVE / ALTER TYPE DECLERATIONS (I.E THE LINE WITH THE :: ABOUT THE FUNCTION DECLERATION)
--    IF YOU ARE UNABLE TO COMPLETE A FUNCTION, LEAVE IT'S ORIGINAL IMPLEMENTATION (I.E. THROW AN ERROR)
-- 3) MAKE SURE THE PROJECT COMPILES (I.E. RUN STACK BUILD AND MAKE SURE THERE ARE NO ERRORS) BEFORE
--    SUBMITTING, FAILURE TO DO SO WILL RESULT IN A MARK OF 0
-- 4) REPLACE macid = "TODO" WITH YOUR ACTUAL MACID (EX. IF YOUR MACID IS jim THEN macid = "jim")
-----------------------------------------------------------------------------------------------------------
-- Name: Quinn Chandler
-- Date: 9/21/2025
{- -----------------------------------------------------------------
 - ***
 - -----------------------------------------------------------------
 - Description:
 -   takes two double types and computes, x^y when x>=0, and -((-x)^y) when x <0
-}
(***) :: Double -> Double -> Double
x *** y = if x >= 0 then x ** y else -((-x) ** y)

{- -----------------------------------------------------------------
 - ===
 - -----------------------------------------------------------------
 - Description:
 -   takes two double types x and y, and checks if they are within 1e-3 of echother
-}
(===) :: Double -> Double -> Bool
x === y =
  let tol = 1e-3
  in abs (x-y) <= tol

{- -----------------------------------------------------------------
 - cubicQ
 - -----------------------------------------------------------------
 - Description:
 -   Takes a, b, and c as type rational, and returns Q as type rational
 -}
cubicQ :: Rational -> Rational -> Rational -> Rational
cubicQ a b c = (3 * a * c - b ^ 2) / (9 * a ^ 2)

{- -----------------------------------------------------------------
 - cubicR
 - -----------------------------------------------------------------
 - Description:
 -    Takes a, b, c, and d as type rational, and returns R as type rational
 -}
cubicR :: Rational -> Rational -> Rational -> Rational -> Rational
cubicR a b c d = (9 * a * b * c - 27 * (a ^ 2) * d - 2 * b ^ 3) / (54 * a ^ 3)

{- -----------------------------------------------------------------
 - cubicDiscSign
 - -----------------------------------------------------------------
 - Description:
 -   Takes two rational types, q, and r and returns the sign of the discriminant of a cubic function
 -}
cubicDiscSign :: Rational -> Rational -> Int
cubicDiscSign q r =
  let disc = q ^^ 3 + r ^^ 2
  in if fromRational(disc) === 0 then 
      0
     else if disc > 0 then
      1
     else 
      -1

{- -----------------------------------------------------------------
 - cubicRoot
 - -----------------------------------------------------------------
 - Description:
 -   takes two double types and returns the cube root of a number. This is done by calling the *** function
 -}
cubicRoot :: Double -> Double
cubicRoot x = x *** (1/3)

{- -----------------------------------------------------------------
 - cubicS
 - -----------------------------------------------------------------
 - Description:
 -   Takes two rational types being q and r, returns S as a double type
 -}
cubicS :: Rational -> Rational -> Double
cubicS q r = cubicRoot((fromRational(r) + (fromRational(q) ^^ 3 + fromRational(r) ^^ 2) ** (1/2)))

{- -----------------------------------------------------------------
 - cubicT
 - -----------------------------------------------------------------
 - Description:
 -   Takes two rational types being q and r, returns T as a double type
 -}
cubicT :: Rational -> Rational -> Double
cubicT q r = cubicRoot((fromRational(r) - (fromRational(q) ^^ 3 + fromRational(r )^^ 2) ** (1/2)))

{- -----------------------------------------------------------------
 - cubicRealSolutions
 - -----------------------------------------------------------------
 - Description:
 -   returns the cubic real solutions of a cubic function. It takes four rational types and returns a list of Doubles that are the solutions
 -   the function uses many local varables defined from the functions, cubicDiscSign, cubicS, cubicT, cubicQ and cubicR
 -   it has one local varable unique to itself, subtractionConstant which is always subrtacted from the solution
 -}
cubicRealSolutions :: Rational -> Rational -> Rational -> Rational -> [Double]
cubicRealSolutions a b c d
  | a == 0      = []
  | sign == -1  = []
  | sign ==  0  = [
      s + t - subtractionConstant,
      (-0.5) * (s + t) - subtractionConstant,
      (-0.5) * (s + t) - subtractionConstant
    ]
  | sign ==  1  = [s + t - subtractionConstant]
  | otherwise   = []
  where
    sign = cubicDiscSign q r
    s    = cubicS q r
    t    = cubicT q r
    q    = cubicQ a b c
    r    = cubicR a b c d
    subtractionConstant = fromRational(b) / (3 * fromRational(a))

{- -----------------------------------------------------------------
 - Test Cases
 - -----------------------------------------------------------------
 -}

-- cubicRealSolutions 0 0 0 0
--  []      (As expected)
-- cubicRealSolutions 0 1 1 1
--  []      (As expected)
-- cubicRealSolutions 1 (-6) 11 (-6)
--  []    (As expected)
-- cubicRealSolutions 1 1 1 1
--  [-1.0]    (As expected)
-- cubicRealSolutions 2 3 2 2
--  [-1.317182646506773]   (As expected)
-- cubicRealSolutions 1 (-3) 3 (-1)
--  [1.0,1.0,1.0]   (As expected)
-- cubicRealSolutions 1 0 (-3) 1
--  []    (As expected)
-- cubicRealSolutions 2 0 (-4) 1
--  []    (As expected)
-- cubicRealSolutions 1 0 (-1) (-1)
--  [1.324717957244746]   (As expected)
