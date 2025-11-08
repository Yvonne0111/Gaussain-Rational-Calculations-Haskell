{-|
Module      : 1JC3-Assign2.Assign_2.hs
Copyright   :  (c) William M. Farmer 2024
License     :  GPL (see the LICENSE file)
Maintainer  :  none
Stability   :  experimental
Portability :  portable

Description:
  Assignment 2 - McMaster CS 1JC3 2025

  Modified by W. M. Farmer 9 October 2025
-}
module Assign_2 where

--------------------------------------------------------------------------------
-- INSTRUCTIONS              README!!!
--------------------------------------------------------------------------------
-- 1) DO NOT DELETE/ALTER ANY CODE ABOVE THESE INSTRUCTIONS
-- 2) DO NOT REMOVE / ALTER TYPE DECLARATIONS (I.E THE LINE WITH THE :: ABOUT
--    THE FUNCTION DECLARATION). IF YOU ARE UNABLE TO COMPLETE A FUNCTION, LEAVE
--    IT'S ORIGINAL IMPLEMENTATION (I.E. THROW AN ERROR)
-- 3) MAKE SURE THE PROJECT COMPILES (I.E. RUN `stack build` AND MAKE SURE THERE
--    ARE NO ERRORS) BEFORE SUBMITTING. FAILURE TO DO SO WILL RESULT IN A MARK
--    OF 0!
-- 4) REPLACE macid = "TODO" WITH YOUR ACTUAL MACID (EX. IF YOUR MACID IS
--    "jim123" THEN `macid = "jim123"`). REMEMBER THAT YOUR MACID IS THE FIRST
--    PART OF YOUR SCHOOL EMAIL (I.E. IF YOUR EMAIL IS "jim123@mcmaster.ca",
--    THEN YOUR MACID IS "jim123"). FAILURE TO DO SO WILL RESULT IN A MARK OF 0!
--------------------------------------------------------------------------------

-- Name: Xinyan Zhou
-- Date: 2025 October 24
macid :: String
macid = "zhoux220"

type GaussianRat = (Rational,Rational)

{- -----------------------------------------------------------------
 - gaussReal
 - -----------------------------------------------------------------
 - Description:
 -   For a Gaussian rational number a + bi where i^2 = -1, return
 -   the real part a.
 - -----------------------------------------------------------------
 - |   Input    | A Gaussian rational number (a, b)                |
 - -----------------------------------------------------------------
 - |   Output   | The real part a                                  |
 - -----------------------------------------------------------------
 -}
gaussReal :: GaussianRat -> Rational
gaussReal (a, b) = a 

{- -----------------------------------------------------------------
 - gaussImag
 - -----------------------------------------------------------------
 - Description:
 -   For a Gaussian rational number (a + bi) where i^2 = -1, return
 -   the imaginary part b.
 - -----------------------------------------------------------------
 - |   Input    | A Gaussian rational number (a, b)                |
 - -----------------------------------------------------------------
 - |   Output   | The imaginary part b                             |
 - -----------------------------------------------------------------
 -}
gaussImag :: GaussianRat -> Rational
gaussImag (a, b) = b 

{- -----------------------------------------------------------------
 - gaussConj
 - -----------------------------------------------------------------
 - Description:
 -   For a Gaussian rational number (a + bi) where i^2 = -1, return
 -   the conjugate a - b*i.
 - -----------------------------------------------------------------
 - |   Input    | A Gaussian rational number (a, b)                |
 - -----------------------------------------------------------------
 - |   Output   | The conjugate (a, -b)                            |
 - -----------------------------------------------------------------
 -}
gaussConj :: GaussianRat -> GaussianRat
gaussConj (a, b) = (a, -b)

{- -----------------------------------------------------------------
 - gaussAdd
 - -----------------------------------------------------------------
 - Description:
 -   For two Gausssian rational numbers (a0 + b0*i) and (a1 + b1*i),
 -   return the addition of them, which is (a0 + a1) + (b0 + b1)*i.
 - -----------------------------------------------------------------
 - |   Input    | Two Gaussian rationals (a0, b0) and (a1, b1)     |
 - -----------------------------------------------------------------
 - |   Output   | Their sum (a0 + a1, b0 + b1)                     |
 - -----------------------------------------------------------------
 -}
gaussAdd :: GaussianRat -> GaussianRat -> GaussianRat
gaussAdd (a0, b0) (a1, b1) = (a0 + a1, b0 + b1)


{- -----------------------------------------------------------------
 - gaussMul
 - -----------------------------------------------------------------
 - Description:
 -   For two Gausssian rational numbers (a0 + b0i) and (a1 + b1i),
 -   return the multiplication of them, which is
 -   (a0*a1 - b0*b1) + (a0*b1 + a1*b0)*i.
 - -----------------------------------------------------------------
 - |   Input    | Two Gaussian rationals (a0, b0) and (a1, b1)     |
 - -----------------------------------------------------------------
 - |   Output   | Their product (a0*a1 - b0*b1, a0*b1 + b0*a1)     |
 - -----------------------------------------------------------------
 -}
gaussMul :: GaussianRat -> GaussianRat -> GaussianRat
gaussMul (a0, b0) (a1, b1) = (a0*a1 - b0*b1, a0*b1 + a1*b0)


{- -----------------------------------------------------------------
 - gaussRecip
 - -----------------------------------------------------------------
 - Description:
 -   For a Gaussian rational number (a + bi), return the reciprocal
 -   (multiplicative inverse) a/(a^2 + b^2) - b/(a^2 + b^2)*i.
 - -----------------------------------------------------------------
 - |   Input    | A Gaussian rational (a, b)                       |
 - -----------------------------------------------------------------
 - |   Output   | Its reciporocal a/(a^2 + b^2) - b/(a^2 + b^2)*i  |
 - -----------------------------------------------------------------
 -}
gaussRecip :: GaussianRat -> GaussianRat
gaussRecip (a, b) = (a/(a^2 + b^2), -(b/(a^2 + b^2)))

{- -----------------------------------------------------------------
 - gaussNorm
 - -----------------------------------------------------------------
 - Description:
 -   Return the norm of a Gaussian rational, which is the multiplication
 -   of it with its conjugate, i.e., (a + bi)*(a − bi) = a^2 + b^2.
 - -----------------------------------------------------------------
 - |   Input    | A Gaussian rational (a, b)                       |
 - -----------------------------------------------------------------
 - |   Output   | Its norm a^2 + b^2                               |
 - -----------------------------------------------------------------
 -}
gaussNorm :: GaussianRat -> Rational
gaussNorm (a, b) = fst (gaussMul (a, b) (gaussConj (a, b)))

{- -----------------------------------------------------------------
 - gaussAddList
 - -----------------------------------------------------------------
 - Description:
 -   Adds a list of Gaussian rationals together.
 - -----------------------------------------------------------------
 - |   Input    | A list of Gaussian rationals                     |
 - -----------------------------------------------------------------
 - |   Output   | The sum of all Gaussian rationals in the list    |
 - -----------------------------------------------------------------
 -}
gaussAddList :: [GaussianRat] -> GaussianRat
gaussAddList [] = (0, 0)
gaussAddList (x:xs) = gaussAdd x (gaussAddList xs)

{- -----------------------------------------------------------------
 - gaussMulList
 - -----------------------------------------------------------------
 - Description:
 -   Multiplies a list of Gaussian rationals together.
 - -----------------------------------------------------------------
 - |   Input    | A list of Gaussian rationals                     |
 - -----------------------------------------------------------------
 - |   Output   | The product of all Gaussian rationals in the list|
 - -----------------------------------------------------------------
 -}
gaussMulList :: [GaussianRat] -> GaussianRat
gaussMulList [] = (1, 0)
gaussMulList (x:xs) = gaussMul x (gaussMulList xs)

{- ------------------------------------------------------------------------
 - gaussCircle
 - ------------------------------------------------------------------------
 - Description:
 -   Given a list xs of type [GaussianRat] and a nonnegative rational r of
 -   type Rational, returns a list xs’ of the members x of xs such that
 -   gaussNorm x is strictly less than r.
 - ------------------------------------------------------------------------------
 - |   Input    | A list of Gaussian rationals and a nonnegactive rational r    |
 - ------------------------------------------------------------------------------
 - |   Output   | All Gaussianrationals x in the list such that gaussNorm x < r |
 - ------------------------------------------------------------------------------
 -}
gaussCircle :: [GaussianRat] -> Rational -> [GaussianRat]
gaussCircle xs r = [x | x <- xs, gaussNorm x < r]



{-
------------------------------------------------------------------------------
- TEST PLAN
- ----------------------------------------------------------------------------

- ----------------------------------------------------------------------------
- Function: gaussConj
- ----------------------------------------
- Test Case Number: 1
- Input: gaussConj (2, 3)
- Expected Output: (2 % 1, (-3) % 1)
- Actual Output: (2 % 1, (-3) % 1)

- Test Case Number: 2
- Input: gaussConj (1, -1)
- Expected Output: (1 % 1, 1 % 1)
- Actual Output: (1 % 1, 1 % 1)

- Test Case Number: 3
- Input: gaussConj (-4, 0)
- Expected Output: ((-4) % 1, 0 % 1)
- Actual Output: ((-4) % 1, 0 % 1)

- Test Case Number: 4
- Input: gaussConj (0, 5)
- Expected Output: (0 % 1, (-5) % 1)
- Actual Output: (0 % 1, (-5) % 1)

- --------------------------------------------------------------------------
- Function: gaussAdd
- ----------------------------------------
- Test Case Number: 1
- Input: gaussAdd (2, 3) (1, -1)
- Expected Output: (3 % 1, 2 % 1)
- Actual Output: (3 % 1, 2 % 1)

- Test Case Number: 2
- Input: gaussAdd (-4, 0) (0, 5)
- Expected Output: ((-4) % 1, 5 % 1)
- Actual Output: ((-4) % 1, 5 % 1)

- Test Case Number: 3
- Input: gaussAdd (2, 3) (-4, 0)
- Expected Output: ((-2) % 1, 3 % 1)
- Actual Output: ((-2) % 1, 3 % 1)

- Test Case Number: 4
- Input: gaussAdd (1, -1) (0, 0)
- Expected Output: (1 % 1, (-1) % 1)
- Actual Output: (1 % 1, (-1) % 1)

- -------------------------------------------------------------------------
- Function: gaussMul
- ----------------------------------------
- Test Case Number: 1
- Input: gaussMul (2, 3) (1, 1)
- Expected Output: ((-1) % 1, 5 % 1)
- Actual Output: ((-1) % 1, 5 % 1)

- Test Case Number: 2
- Input: gaussMul (-4, 0) (0, 5)
- Expected Output: (0 % 1, (-20) % 1)
- Actual Output: (0 % 1, (-20) % 1)

- Test Case Number: 3
- Input: gaussMul (2, 3) (0, 0)
- Expected Output: (0 % 1, 0 % 1)
- Actual Output: (0 % 1, 0 % 1)

- Test Case Number: 4
- Input: gaussMul (1, -1) (-4, 0)
- Expected Output: ((-4) % 1, 4 % 1)
- Actual Output: ((-4) % 1, 4 % 1)

- -------------------------------------------------------------------------
- Function: gaussRecip
- ----------------------------------------
- Test Case Number: 1
- Input: gaussRecip (1, -1)
- Expected Output: (1 % 2, 1 % 2)
- Actual Output: (1 % 2, 1 % 2)

- Test Case Number: 2
- Input: gaussRecip (2, 3)
- Expected Output: (2 % 13, (-3) % 13)
- Actual Output: (2 % 13, (-3) % 13)

- Test Case Number: 3
- Input: gaussRecip (0, 5)
- Expected Output: (0, (-1) % 5)
- Actual Output: (0, (-1) % 5)

- Test Case Number: 4
- Input: gaussRecip (-4, 0)
- Expected Output: ((-1) % 4, 0 % 1)
- Actual Output: ((-1) % 4, 0 % 1)

- ---------------------------------------------------------------------------------
- Function: gaussNorm
- ----------------------------------------
- Test Case Number: 1
- Input: gaussNorm (2, 3)
- Expected Output: 13 % 1
- Actual Output: 13 % 1

- Test Case Number: 2
- Input: gaussNorm (1, -1)
- Expected Output: 2 % 1
- Actual Output: 2 % 1

- Test Case Number: 3
- Input: gaussNorm (0, 5)
- Expected Output: 25 % 1
- Actual Output: 25 % 1

- Test Case Number: 4
- Input: gaussNorm (-4, 0)
- Expected Output: 16 % 1
- Actual Output: 16 % 1

- ---------------------------------------------------------------------------------
- Function: gaussAddList
- ----------------------------------------
- Test Case Number: 1
- Input: gaussAddList []
- Expected Output: (0 % 1, 0 % 1)
- Actual Output: (0 % 1, 0 % 1)

- Test Case Number: 2
- Input: gaussAddList [(1, 1), (1, -1), (2, 3)]
- Expected Output: (4 % 1, 3 % 1)
- Actual Output: (4 % 1, 3 % 1)

- Test Case Number: 3
- Input: gaussAddList [(2, -3), (-2, 3)]
- Expected Output: (0 % 1, 0 % 1)
- Actual Output: (0 % 1, 0 % 1)

- Test Case Number: 4
- Input: gaussAddList [(0, 5), (-4, 0), (1, -1), (2, 3)]
- Expected Output: ((-1) % 1, 7 % 1)
- Actual Output: ((-1) % 1, 7 % 1)

- -------------------------------------------------------------------------
- Function: gaussMulList
- ----------------------------------------
- Test Case Number: 1
- Input: gaussMulList []
- Expected Output: (1 % 1, 0 % 1)
- Actual Output: (1 % 1, 0 % 1)

- Test Case Number: 2
- Input: gaussMulList [(1, 1), (1, -1), (2, 3)]
- Expected Output: (4 % 1, 3 % 1)
- Actual Output: (4 % 1, 3 % 1)

- Test Case Number: 3
- Input: gaussMulList [(2, 3), (3, 2)]
- Expected Output: (0 % 1, 13 % 1)
- Actual Output: (0 % 1, 13 % 1)

- Test Case Number: 4
- Input: gaussMulList [(0, 5), (-4, 0), (1, -1), (2, 3)]
- Expected Output: (20 % 1, (-100) % 1)
- Actual Output: (20 % 1, (-100) % 1)

- -------------------------------------------------------------------------
- Function: gaussCircle
- ----------------------------------------
- Test Case Number: 1
- Input: gaussCircle [(1, 2), (3, 4), (0, 1), (0, 0)] 10
- Expected Output: [(1 % 1, 2 % 1), (0 % 1, 1 % 1), (0 % 1, 0 % 1)]
- Actual Output: [(1 % 1, 2 % 1), (0 % 1, 1 % 1), (0 % 1, 0 % 1)]

- Test Case Number: 2
- Input: gaussCircle [(1, 1)] 2
- Expected Output: []
- Actual Output: []

- Test Case Number: 3
- Input: gaussCircle [(5, 4), (1, 0), (0, 1)] 2
- Expected Output: [(1 % 1, 0 % 1), (0 % 1, 1 % 1)]
- Actual Output: [(1 % 1, 0 % 1), (0 % 1, 1 % 1)]

- Test Case Number: 4
- Input: gaussCircle [(0,0), (1,0), (1,1), (2,1), (2,2)] (-2)
- Expected Output: []
- Actual Output: []

- -------------------------------------------------------------------------
-}
