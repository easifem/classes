! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

MODULE AbstractOrthopol1D_Class
USE String_Class, ONLY: String
USE GlobalData
USE AbstractBasis_Class
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                       AbstractOrthopol1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Abstract base type of 1D orthogonal polynomials
!
! This type holds an orthogonal polynomial of order `n` in one variable.
! The polynomial follows a three-term recurrence relation.
! Each object stores the recurrence coefficients for its own order.
! It also points to the polynomials of order `n-1` and `n-2`.
! These pointers form a chain that ends at order 0.
!
! The type is abstract.
! A child type supplies the weight function, the recurrence
! coefficients, the zeros and the quadrature rules.
!
! The type extends `AbstractBasis1D_`.
!
! @note
! All components are private.
! Use `Initiate` to build the chain and `DEALLOCATE` to free it.
! @endnote
!
! See also: [[AbstractOrthopol1D_:Initiate]],
! [[AbstractOrthopol1D_:DEALLOCATE]]

TYPE, ABSTRACT, EXTENDS(AbstractBasis1D_) :: AbstractOrthopol1D_
  PRIVATE
  LOGICAL(LGT) :: isInit = .FALSE.
    !! true after `Initiate`, false after `DEALLOCATE`
  INTEGER(I4B) :: n = 0
    !! order of orthogonal polynomial
  REAL(DFP) :: an_1 = 0.0_DFP
    !! recurrence coefficient $\alpha_{n-1}$
  REAL(DFP) :: bn_1 = 0.0_DFP
    !! recurrence coefficient $\beta_{n-1}$
  REAL(DFP) :: sn_1 = 1.0_DFP
    !! scale for $Orthopol_{n-1}$
  REAL(DFP) :: sn_2 = 1.0_DFP
    !! scale for $Orthopol_{n-2}$
  CLASS(AbstractOrthopol1D_), POINTER :: Jn_1 => NULL()
    !! polynomial of order n-1, owned by this object
  CLASS(AbstractOrthopol1D_), POINTER :: Jn_2 => NULL()
    !! polynomial of order n-2, a link into the `Jn_1` chain
CONTAINS
  !!
  !! @ConstructorMethods
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => Orthopol_Initiate
  PROCEDURE, PRIVATE, PASS(obj) :: Initiate1 => &
    & Orthopol_Initiate1
  PROCEDURE, PRIVATE, PASS(obj) :: Initiate2 => &
    & Orthopol_Initiate2
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => Orthopol_Deallocate
  !! Deallocate the data
  PROCEDURE, PRIVATE, PASS(obj) :: Deallocate1 => Orthopol_Deallocate1
  !! Deallocate the data
  PROCEDURE, PRIVATE, PASS(obj) :: Deallocate2 => Orthopol_Deallocate2
  !! Deallocate the data
  PROCEDURE, PUBLIC, PASS(obj) :: isInitiated => Orthopol_isInitiated
  !! Returns true if `Initiate` has run on the object
  !!
  !! @IOMethods
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: Display => Orthopol_Display
  !! Display the content
  !!
  !! @GetMethods
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: GetJn1Pointer => Orthopol_GetJn1Pointer
  !! Return pointer to `Jn_1`
  PROCEDURE, PUBLIC, PASS(obj) :: GetJn2Pointer => Orthopol_GetJn2Pointer
  !! Return pointer to `Jn_2`
  PROCEDURE, PUBLIC, PASS(obj) :: GetOrder => Orthopol_GetOrder
  !! Return the order of the polynomial
  PROCEDURE, PUBLIC, PASS(obj) :: EvalScalar => Orthopol_EvalScalar
  !! Evaluate the polynomial
  PROCEDURE, PUBLIC, PASS(obj) :: BasisEvalScalar => &
    & Orthopol_BasisEvalScalar
  !! Evaluate all the basis from n=0 to n=n at a given point
  PROCEDURE, PUBLIC, PASS(obj) :: BasisEvalVector => &
    & Orthopol_BasisEvalVector
  !! Evaluate all the basis (n=0,1,...,n) at several points
  GENERIC, PUBLIC :: BasisEval => &
    & BasisEvalScalar, BasisEvalVector
  !! Generic function for evaluating values of all basis
  PROCEDURE, PUBLIC, PASS(obj) :: P0 => Orthopol_P0
  !! Evaluate the polynomial of order 0
  PROCEDURE, PUBLIC, PASS(obj) :: Pm1 => Orthopol_Pm1
  !! Evaluate the polynomial of order -1
  PROCEDURE, PUBLIC, PASS(obj) :: dP0 => Orthopol_dP0
  !! Evaluate the gradient of the polynomial of order 0
  PROCEDURE, PUBLIC, PASS(obj) :: dPm1 => Orthopol_dPm1
  !! Evaluate the gradient of the polynomial of order -1
  PROCEDURE, PUBLIC, PASS(obj) :: EvalGradient => &
    & Orthopol_EvalGradientScalar
  !! Evaluate the polynomial Gradient
  PROCEDURE, PUBLIC, PASS(obj) :: BasisEvalGradientScalar => &
    & Orthopol_BasisEvalGradientScalar
  !! Evaluate grad of all the basis (n=0,1,...,n) at a given point
  PROCEDURE, PUBLIC, PASS(obj) :: BasisEvalGradientVector => &
    & Orthopol_BasisEvalGradientVector
  !! Evaluate grad of all the basis (n=0,1,...,n) at several points
  GENERIC, PUBLIC :: BasisEvalGradient => &
    & BasisEvalGradientScalar, BasisEvalGradientVector
  !! Generic function for evaluating gradient of all basis
  PROCEDURE, PUBLIC, PASS(obj) :: GetStringToDisplay => &
    & Orthopol_GetStringToDisplay
  !! Get the string for display
  PROCEDURE(Orthopol_GetStringForUID), DEFERRED, PUBLIC, PASS(obj) :: &
    & GetStringForUID
  !! Get String for unique ID
  PROCEDURE(Orthopol_Weight), DEFERRED, PUBLIC, PASS(obj) :: Weight
  !! Weight function
  PROCEDURE(Orthopol_GetRecurrenceCoeff), DEFERRED, PUBLIC, PASS(obj) :: &
    & GetRecurrenceCoeff
  PROCEDURE(Orthopol_GetCoeffScale), DEFERRED, PUBLIC, PASS(obj) :: &
    & GetCoeffScale
  !! Get recurrence coefficient
  PROCEDURE(Orthopol_Zeros), DEFERRED, PUBLIC, PASS(obj) :: Zeros
  !! zeros of polynomial
  PROCEDURE(Orthopol_GaussQuadrature), DEFERRED, PUBLIC, PASS(obj) :: &
    & GaussQuadrature
  !! Gauss quadrature points and weights
  PROCEDURE(Orthopol_GaussRadauQuadrature), DEFERRED, PUBLIC, PASS(obj) :: &
    & GaussRadauQuadrature
  !! Gauss-Radau quadrature points
  PROCEDURE(Orthopol_GaussLobattoQuadrature), DEFERRED, PUBLIC, PASS(obj) &
    & :: GaussLobattoQuadrature
  !! Gauss-Lobatto quadrature points and weights
  !!
  !! @SetMethods
  !!
  PROCEDURE, PRIVATE, PASS(obj) :: SetParam => Orthopol_SetParam
  !!
END TYPE AbstractOrthopol1D_

PUBLIC :: AbstractOrthopol1D_

!----------------------------------------------------------------------------
!                                                 AbstractOrthopol1DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper for [[AbstractOrthopol1D_]]
!
! Use this type to hold an array of pointers to orthogonal polynomials.

TYPE :: AbstractOrthopol1DPointer_
  CLASS(AbstractOrthopol1D_), POINTER :: ptr => NULL()
    !! pointer to an orthogonal polynomial
END TYPE AbstractOrthopol1DPointer_

PUBLIC :: AbstractOrthopol1DPointer_

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-31
! summary: Deallocate the polynomial and its recurrence chain
!
! This routine resets all components of `obj` to their defaults.
! It also frees the polynomials of lower order that `obj` owns.
! After the call, `obj` is not initiated.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/Deallocate_test_1.F90)
!
! See also: [[Orthopol_Initiate]], [[Orthopol_isInitiated]]

INTERFACE
  MODULE RECURSIVE SUBROUTINE Orthopol_Deallocate(obj)
    CLASS(AbstractOrthopol1D_), INTENT(INOUT) :: obj
    !! orthogonal polynomial to deallocate
  END SUBROUTINE Orthopol_Deallocate
END INTERFACE

INTERFACE AbstractOrthopol1DDeallocate
  MODULE PROCEDURE Orthopol_Deallocate
END INTERFACE AbstractOrthopol1DDeallocate

PUBLIC :: AbstractOrthopol1DDeallocate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-31
! summary: Reset `obj` and free the `Jn_1` chain
!
! This routine resets the parent data and the order, the recurrence
! coefficients and the scales of `obj`.
! It then frees the polynomial of order `n-1` and, in turn, all lower
! orders.
! It does not touch the `Jn_2` links.
!
! @note
! This is a private helper of [[Orthopol_Deallocate]].
! Call that routine instead.
! @endnote
!
! See also: [[Orthopol_Deallocate]], [[Orthopol_Deallocate2]]

INTERFACE
  MODULE RECURSIVE SUBROUTINE Orthopol_Deallocate1(obj)
    CLASS(AbstractOrthopol1D_), INTENT(INOUT) :: obj
    !! orthogonal polynomial to reset
  END SUBROUTINE Orthopol_Deallocate1
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-31
! summary: Nullify the `Jn_2` links of `obj` and its chain
!
! This routine sets the `Jn_2` pointer of `obj` to null.
! It repeats this for the polynomial that `Jn_2` pointed to.
! It frees no memory, because `Jn_2` points into the `Jn_1` chain.
!
! @note
! This is a private helper of [[Orthopol_Deallocate]].
! Call that routine instead.
! @endnote
!
! See also: [[Orthopol_Deallocate]], [[Orthopol_Deallocate1]]

INTERFACE
  MODULE RECURSIVE SUBROUTINE Orthopol_Deallocate2(obj)
    CLASS(AbstractOrthopol1D_), INTENT(INOUT) :: obj
    !! orthogonal polynomial whose `Jn_2` links to clear
  END SUBROUTINE Orthopol_Deallocate2
END INTERFACE

!----------------------------------------------------------------------------
!                                             isInitiated@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-31
! summary: Check whether the polynomial is initiated
!
! This function returns `.TRUE.` after `Initiate`, for every order.
! It returns `.FALSE.` for a new object and after `DEALLOCATE`.
! All polynomials in the chain of an initiated object are initiated
! too.
!
! Changes:
!   - 2026-12-15: Returns `.TRUE.` also for order 0
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if `obj` is initiated
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/isInitiated_test_1.F90)
!
! See also: [[Orthopol_Initiate]], [[Orthopol_Deallocate]]

INTERFACE
  MODULE ELEMENTAL FUNCTION Orthopol_isInitiated(obj) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial to check
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` is initiated
  END FUNCTION Orthopol_isInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-31
! summary: Build the chain of polynomials of the three-term recurrence
!
! This routine builds the orthogonal polynomial of order `n`.
! It also builds all polynomials of lower order that it needs.
!
! 1. It deallocates `obj`.
! 2. It builds the `Jn_1` chain from order `n` down to order 0.
! 3. It links the `Jn_2` pointers.
!
! The values `coeff(k, 1)` and `coeff(k, 2)` are the recurrence
! coefficients $\alpha_k$ and $\beta_k$ for order `k`.
! The values `scale(k, 1)` and `scale(k, 2)` are the matching scales.
! The routine reads the rows `0` to `n-1` of both arrays.
!
! For `n = 0` the chain is `obj` alone.
! The routine then reads neither array.
!
! Changes:
!   - 2026-12-15: Order 0 works, it crashed before
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/Initiate_test_1.F90)
! - [test 2](|classes|AbstractOrthopol1D/examples/Initiate_test_2.F90)
!   with order 0
! - [test 3](|classes|AbstractOrthopol1D/examples/Initiate_test_3.F90)
!   with the unique ID of each polynomial
!
! See also: [[Orthopol_Initiate1]], [[Orthopol_Initiate2]],
! [[Orthopol_Deallocate]]

INTERFACE
  MODULE RECURSIVE SUBROUTINE Orthopol_Initiate(obj, varname, n, &
    & coeff, scale)
    CLASS(AbstractOrthopol1D_), INTENT(INOUT) :: obj
    !! polynomial to build
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! name of the variable of the polynomial
    INTEGER(I4B), INTENT(IN) :: n
    !! order of polynomial
    REAL(DFP), INTENT(IN) :: coeff(0:, 1:)
    !! recurrence coefficients, rows `0:n-1`, column 1 is alpha
    !! and column 2 is beta
    REAL(DFP), INTENT(IN) :: SCALE(0:, 1:)
    !! scaling coefficients, rows `0:n-1`, column 1 is for order
    !! `n-1` and column 2 is for order `n-2`
  END SUBROUTINE Orthopol_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-31
! summary: Build the `Jn_1` chain of the polynomial
!
! This routine sets the order, the coefficients and the scales of `obj`.
! Then it allocates `Jn_1` as a copy of `obj` and builds it for order
! `n-1`.
! It stops when `n` is 0 or less.
! In that case it sets the coefficients to their defaults and nullifies
! `Jn_1` and `Jn_2`.
!
! This routine does not set the `Jn_2` links, and it does not deallocate
! `obj` first.
!
! @note
! This is a private helper of [[Orthopol_Initiate]].
! Call that routine instead.
! @endnote
!
! See also: [[Orthopol_Initiate]], [[Orthopol_Initiate2]]

INTERFACE
  MODULE RECURSIVE SUBROUTINE Orthopol_Initiate1(obj, varname, n, &
      & coeff, scale)
    CLASS(AbstractOrthopol1D_), INTENT(INOUT) :: obj
    !! polynomial to build
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! name of the variable of the polynomial
    INTEGER(I4B), INTENT(IN) :: n
    !! order of polynomial
    REAL(DFP), INTENT(IN) :: coeff(0:, 1:)
    !! recurrence coefficients, rows `0:n-1`, column 1 is alpha
    !! and column 2 is beta
    REAL(DFP), INTENT(IN) :: SCALE(0:, 1:)
    !! scaling coefficients, rows `0:n-1`
  END SUBROUTINE Orthopol_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-31
! summary: Link the `Jn_2` pointers of a chain
!
! This routine sets the `Jn_2` link of `obj` and of every polynomial in
! its `Jn_1` chain.
! The link points to the polynomial whose order is lower by 2.
! Polynomials of order 1 and 0 get no link.
!
! @note
! This is a private helper of [[Orthopol_Initiate]].
! Call that routine instead.
! @endnote
!
! Changes:
!   - 2026-12-15: Removed the argument `j1`; order 0 is allowed
!
! See also: [[Orthopol_Initiate]], [[Orthopol_Initiate1]]

INTERFACE
  MODULE SUBROUTINE Orthopol_Initiate2(obj)
    CLASS(AbstractOrthopol1D_), INTENT(INOUT) :: obj
    !! polynomial of the highest order, its `Jn_1` chain is built
  END SUBROUTINE Orthopol_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-31
! summary: Display the orthogonal polynomial
!
! This routine prints the description of `obj` with the message `msg`.
! Then it prints the polynomial of order `n-1`, and so on down to
! order 0.
! Each polynomial uses the same `msg`.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/Display_test_1.F90)
!
! See also: [[Orthopol_GetStringToDisplay]]

INTERFACE
  MODULE RECURSIVE SUBROUTINE Orthopol_Display(obj, msg, unitno)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial to display
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message printed with each polynomial
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number to print to
  END SUBROUTINE Orthopol_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetJn1Pointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Return the pointer to `Jn_1`
!
! This function returns a pointer to the polynomial of order `n-1`.
! If `Jn_1` of `obj` is not associated, it returns a null pointer.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/Eval_test_1.F90)
!
! See also: [[Orthopol_GetJn2Pointer]]

INTERFACE
  MODULE FUNCTION Orthopol_GetJn1Pointer(obj) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    CLASS(AbstractOrthopol1D_), POINTER :: ans
    !! pointer to the polynomial of order `n-1`, or null
  END FUNCTION Orthopol_GetJn1Pointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetJn1Pointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Return the pointer to `Jn_2`
!
! This function returns a pointer to the polynomial of order `n-2`.
! If `Jn_2` of `obj` is not associated, it returns a null pointer.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/Deallocate_test_1.F90)
!
! See also: [[Orthopol_GetJn1Pointer]]

INTERFACE
  MODULE FUNCTION Orthopol_GetJn2Pointer(obj) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    CLASS(AbstractOrthopol1D_), POINTER :: ans
    !! pointer to the polynomial of order `n-2`, or null
  END FUNCTION Orthopol_GetJn2Pointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Return the order of the polynomial
!
! This function returns the component `n` of `obj`.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetOrder(obj) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    INTEGER(I4B) :: ans
    !! order of the polynomial
  END FUNCTION Orthopol_GetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluate the polynomial at one point
!
! This function returns the value of the polynomial at `x`.
!
! - For order -1 it returns the value of [[Orthopol_Pm1]].
! - For order 0 it returns the value of [[Orthopol_P0]].
! - For a higher order it uses the three-term recurrence.
!
! The recurrence visits each polynomial of the `Jn_1` chain once.
! The cost per point grows linearly with the order.
! If `Jn_1` is not associated, the lower orders have the value 0.
!
! The function is elemental, so `x` can be an array.
!
! Changes:
!   - 2026-12-15: The function is elemental, it was recursive and pure
!   - 2026-12-15: The cost is linear in the order, it was exponential
!
! Formula:
!   $$ P_n(x) = (x - \alpha_{n-1}) s_{n-1} P_{n-1}(x)
!   - \beta_{n-1} s_{n-2} P_{n-2}(x) $$
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/Eval_test_1.F90)
! - [test 2](|classes|AbstractOrthopol1D/examples/Eval_test_2.F90)
!   with a high order
!
! See also: [[Orthopol_EvalGradientScalar]]

INTERFACE
  MODULE ELEMENTAL FUNCTION Orthopol_EvalScalar(obj, x) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    REAL(DFP), INTENT(IN) :: x
    !! point at which to evaluate
    REAL(DFP) :: ans
    !! value of the polynomial at `x`
  END FUNCTION Orthopol_EvalScalar
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluate the polynomial of order 0
!
! This function returns 1 for every `x`.
! It is elemental, so `x` can be an array.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/P0_test_1.F90)
!
! See also: [[Orthopol_Pm1]], [[Orthopol_dP0]]

INTERFACE
  MODULE ELEMENTAL FUNCTION Orthopol_P0(obj, x) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial; it is not used
    REAL(DFP), INTENT(IN) :: x
    !! point at which to evaluate
    REAL(DFP) :: ans
    !! value 1
  END FUNCTION Orthopol_P0
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluate the polynomial of order -1
!
! This function returns 0 for every `x`.
! It is elemental, so `x` can be an array.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/P0_test_1.F90)
!
! See also: [[Orthopol_P0]], [[Orthopol_dPm1]]

INTERFACE
  MODULE ELEMENTAL FUNCTION Orthopol_Pm1(obj, x) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial; it is not used
    REAL(DFP), INTENT(IN) :: x
    !! point at which to evaluate
    REAL(DFP) :: ans
    !! value 0
  END FUNCTION Orthopol_Pm1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluate the gradient of the polynomial of order 0
!
! This function returns 0 for every `x`.
! It is elemental, so `x` can be an array.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/P0_test_1.F90)
!
! See also: [[Orthopol_P0]], [[Orthopol_dPm1]]

INTERFACE
  MODULE ELEMENTAL FUNCTION Orthopol_dP0(obj, x) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial; it is not used
    REAL(DFP), INTENT(IN) :: x
    !! point at which to evaluate
    REAL(DFP) :: ans
    !! value 0
  END FUNCTION Orthopol_dP0
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluate the gradient of the polynomial of order -1
!
! This function returns 0 for every `x`.
! It is elemental, so `x` can be an array.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/P0_test_1.F90)
!
! See also: [[Orthopol_Pm1]], [[Orthopol_dP0]]

INTERFACE
  MODULE ELEMENTAL FUNCTION Orthopol_dPm1(obj, x) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial; it is not used
    REAL(DFP), INTENT(IN) :: x
    !! point at which to evaluate
    REAL(DFP) :: ans
    !! value 0
  END FUNCTION Orthopol_dPm1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   EvalGradient@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluate the gradient of the polynomial at one point
!
! This function returns the derivative of the polynomial at `x`.
!
! - For order -1 it returns the value of [[Orthopol_dPm1]].
! - For order 0 it returns the value of [[Orthopol_dP0]].
! - For a higher order it differentiates the three-term recurrence.
!
! The recurrence visits each polynomial of the `Jn_1` chain once.
! The cost per point grows linearly with the order.
! If `Jn_1` is not associated, the lower orders have the value 0.
!
! The function is elemental, so `x` can be an array.
!
! Changes:
!   - 2026-12-15: The function is elemental, it was recursive and pure
!   - 2026-12-15: The cost is linear in the order, it was exponential
!
! Formula:
!   $$ P_n'(x) = (x - \alpha_{n-1}) s_{n-1} P_{n-1}'(x)
!   - \beta_{n-1} s_{n-2} P_{n-2}'(x) + s_{n-1} P_{n-1}(x) $$
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/EvalGradient_test_1.F90)
! - [test 2](|classes|AbstractOrthopol1D/examples/EvalGradient_test_2.F90)
!   with a high order
!
! See also: [[Orthopol_EvalScalar]]

INTERFACE
  MODULE ELEMENTAL FUNCTION Orthopol_EvalGradientScalar(obj, x) &
    & RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    REAL(DFP), INTENT(IN) :: x
    !! point at which to evaluate
    REAL(DFP) :: ans
    !! derivative of the polynomial at `x`
  END FUNCTION Orthopol_EvalGradientScalar
END INTERFACE

!----------------------------------------------------------------------------
!                                                      BasisEval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluate all basis polynomials at one point
!
! This function returns the values of the polynomials of order 0 to `n`
! at `x`, where `n` is the order of `obj`.
! It builds them with the three-term recurrence.
! The recurrence uses the coefficients and scales stored in `obj`.
! For order -1 the result has size 0.
!
! Changes:
!   - 2026-12-15: Removed `coeff` and `scale`; the stored values are used
!   - 2026-12-15: Order -1 returns an empty array
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/BasisEval_test_1.F90)
! - [test 2](|classes|AbstractOrthopol1D/examples/BasisEval_test_2.F90)
!   with scaled polynomials and with orders 0 and -1
!
! See also: [[Orthopol_BasisEvalVector]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_BasisEvalScalar(obj, x) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial; its order `n` sets the size of `ans`
    REAL(DFP), INTENT(IN) :: x
    !! point at which to evaluate
    REAL(DFP) :: ans(obj%n + 1)
    !! values of the polynomials of order 0 to `n` at `x`
  END FUNCTION Orthopol_BasisEvalScalar
END INTERFACE

!----------------------------------------------------------------------------
!                                                       BasisEval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluate all basis polynomials at several points
!
! This function returns the values of the polynomials of order 0 to `n`
! at every point of `x`.
! Here `n` is the order of `obj`.
! The result has `SIZE(x)` rows and `n+1` columns.
! Row `i` holds the values at `x(i)`.
! Column `j` holds the polynomial of order `j-1`.
!
! It builds the values with the three-term recurrence.
! The recurrence uses the coefficients and scales stored in `obj`.
! For order -1 the result has no columns.
!
! Changes:
!   - 2026-12-15: Removed `coeff` and `scale`; the stored values are used
!   - 2026-12-15: Order -1 returns an empty array
!
! Formula:
!   $$ ans(i,j) = P_{j-1}(x(i)) $$
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/BasisEval_test_1.F90)
! - [test 2](|classes|AbstractOrthopol1D/examples/BasisEval_test_2.F90)
!   with scaled polynomials and with orders 0 and -1
!
! See also: [[Orthopol_BasisEvalScalar]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_BasisEvalVector(obj, x) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial; its order is `n`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points at which to evaluate
    REAL(DFP) :: ans(SIZE(x), obj%n + 1)
    !! `ans(i, :)` holds the polynomials of order 0 to `n` at `x(i)`.
    !! `ans(:, j)` holds the polynomial of order `j-1` at all points.
  END FUNCTION Orthopol_BasisEvalVector
END INTERFACE

!----------------------------------------------------------------------------
!                                              BasisEvalGradient@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluate the gradient of all basis polynomials at one point
!
! This function returns the derivatives of the polynomials of order 0
! to `n` at `x`, where `n` is the order of `obj`.
! It differentiates the three-term recurrence.
! It reads `coeff` and `scale`, not the values stored in `obj`.
! It uses rows `0` to `n-1` of both arrays.
! For order -1 the result has size 0.
!
! Changes:
!   - 2026-12-15: Implemented the function, it returned undefined values
!   - 2026-12-15: Removed the argument `n`; the order of `obj` is used
!
! Formula:
!   $$ P_k'(x) = (x - \alpha_{k-1}) s_{k-1} P_{k-1}'(x)
!   - \beta_{k-1} s_{k-2} P_{k-2}'(x) + s_{k-1} P_{k-1}(x) $$
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/BasisEvalGradient_test_1.F90)
!
! See also: [[Orthopol_BasisEvalGradientVector]],
! [[Orthopol_BasisEvalScalar]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_BasisEvalGradientScalar(obj, x, &
    & coeff, scale) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial; its order `n` sets the size of `ans`
    REAL(DFP), INTENT(IN) :: x
    !! point at which to evaluate
    REAL(DFP), INTENT(IN) :: coeff(0:, 1:)
    !! recurrence coefficients, rows `0:n-1`, column 1 is alpha
    !! and column 2 is beta
    REAL(DFP), INTENT(IN) :: SCALE(0:, 1:)
    !! scaling coefficients, rows `0:n-1`
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! size `n+1`, derivatives of the polynomials of order 0 to `n`
    !! at `x`
  END FUNCTION Orthopol_BasisEvalGradientScalar
END INTERFACE

!----------------------------------------------------------------------------
!                                             BasisEvalGradient@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluate the gradient of all basis polynomials at several points
!
! This function returns the derivatives of the polynomials of order 0
! to `n` at every point of `x`.
! Here `n` is the order of `obj`.
! The result has `SIZE(x)` rows and `n+1` columns.
!
! It differentiates the three-term recurrence.
! It reads `coeff` and `scale`, not the values stored in `obj`.
! It uses rows `0` to `n-1` of both arrays.
! For order -1 the result has no columns.
!
! Changes:
!   - 2026-12-15: Implemented the function, it returned undefined values
!   - 2026-12-15: Removed the argument `n`; the order of `obj` is used
!
! Formula:
!   $$ ans(i,j) = P_{j-1}'(x(i)) $$
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/BasisEvalGradient_test_1.F90)
!
! See also: [[Orthopol_BasisEvalGradientScalar]],
! [[Orthopol_BasisEvalVector]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_BasisEvalGradientVector(obj, x, &
    & coeff, scale) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial; its order is `n`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points at which to evaluate
    REAL(DFP), INTENT(IN) :: coeff(0:, 1:)
    !! recurrence coefficients, rows `0:n-1`, column 1 is alpha
    !! and column 2 is beta
    REAL(DFP), INTENT(IN) :: SCALE(0:, 1:)
    !! scaling coefficients, rows `0:n-1`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! size `SIZE(x)` by `n+1`; `ans(i, j)` is the derivative of the
    !! polynomial of order `j-1` at `x(i)`
  END FUNCTION Orthopol_BasisEvalGradientVector
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetStringForUID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Return the string for the unique ID of the polynomial
!
! This abstract interface defines `GetStringForUID`.
! Each child type implements it and returns the text that identifies
! the polynomial family.

ABSTRACT INTERFACE
  ELEMENTAL FUNCTION Orthopol_GetStringForUID(obj) RESULT(ans)
    IMPORT AbstractOrthopol1D_, String
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    TYPE(String) :: ans
    !! string that identifies the polynomial
  END FUNCTION Orthopol_GetStringForUID
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetStringToDisplay@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Return the recurrence of the polynomial as text
!
! This function returns one line that shows the recurrence of `obj`.
! The text depends on the order `n` of `obj`.
!
! - For `n = 0`, the text is `P_0( var ) = 1`.
! - For `n = -1`, the text is empty.
! - For `n = 1`, the text shows `P_1` in terms of `P_0`.
! - For larger `n`, the text shows `P_n` in terms of the two
!   polynomials of the chain, `Jn_1` and `Jn_2`.
!
! Here `var` is the variable name stored in `obj`.
! The text shows the numbers with three decimals.
!
! Changes:
!   - 2026-12-15: The factor `( var-a )` shows the variable name, not `x`
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/GetStringToDisplay_test_1.F90)
! - [test 2](|classes|AbstractOrthopol1D/examples/GetStringToDisplay_test_2.F90)
!   with the variable name `t`
!
! See also: [[Orthopol_Display]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetStringToDisplay(obj) RESULT(ans)
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    TYPE(String) :: ans
    !! recurrence of `obj` as text
  END FUNCTION Orthopol_GetStringToDisplay
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Weight@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-02
! summary: Evaluate the weight function at a point
!
! This abstract interface defines `Weight`.
! Each child type implements it and returns the weight function of its
! polynomial family at `x`.

ABSTRACT INTERFACE
  ELEMENTAL FUNCTION Orthopol_Weight(obj, x) RESULT(ans)
    IMPORT AbstractOrthopol1D_, DFP
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    REAL(DFP), INTENT(IN) :: x
    !! point at which to evaluate
    REAL(DFP) :: ans
    !! value of the weight function at `x`
  END FUNCTION Orthopol_Weight
END INTERFACE

!----------------------------------------------------------------------------
!                                      Orthopol_GetRecurrenceCoeff@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-02
! summary: Return the recurrence coefficients of the polynomial family
!
! This abstract interface defines `GetRecurrenceCoeff`.
! Each child type implements it and returns the coefficients of the
! three-term recurrence for orders `0` to `n-1`.
! Column 1 holds alpha and column 2 holds beta.

ABSTRACT INTERFACE
  PURE FUNCTION Orthopol_GetRecurrenceCoeff(obj, n) RESULT(ans)
    IMPORT AbstractOrthopol1D_, I4B, DFP
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of coefficients
    REAL(DFP) :: ans(0:n - 1, 2)
    !! recurrence coefficients, rows `0:n-1`
  END FUNCTION Orthopol_GetRecurrenceCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetCoeffScale@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Return the recurrence and scaling coefficients
!
! This abstract interface defines `GetCoeffScale`.
! Each child type implements it and fills `coeff` and `scale`.
! The arrays suit `Initiate` and the `BasisEvalGradient` methods.
! The optional flags `isMonic` and `isOrthonormal` select the
! normalization of the polynomials.

ABSTRACT INTERFACE
  PURE SUBROUTINE Orthopol_GetCoeffScale(obj, n, coeff, scale, &
    & isMonic, isOrthonormal)
    IMPORT AbstractOrthopol1D_, I4B, DFP, LGT
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of coefficients
    REAL(DFP), INTENT(OUT) :: coeff(0:, 1:)
    !! recurrence coefficients, column 1 is alpha and column 2 is beta
    REAL(DFP), INTENT(OUT) :: SCALE(0:, 1:)
    !! scaling coefficients
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isMonic
    !! if true, the polynomials are monic
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isOrthonormal
    !! if true, the polynomials are orthonormal
  END SUBROUTINE Orthopol_GetCoeffScale
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Zeros@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-02
! summary: Return the zeros of the polynomial
!
! This abstract interface defines `Zeros`.
! Each child type implements it and returns the zeros of `obj`.

ABSTRACT INTERFACE
  FUNCTION Orthopol_Zeros(obj) RESULT(ans)
    IMPORT AbstractOrthopol1D_, DFP
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! zeros of `obj`
  END FUNCTION Orthopol_Zeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                GaussQuadrature@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Return the Gauss quadrature points and weights
!
! This abstract interface defines `GaussQuadrature`.
! Each child type implements it and returns the Gauss points and
! weights for `obj`.
! The result is a two-dimensional array.

ABSTRACT INTERFACE
  FUNCTION Orthopol_GaussQuadrature(obj) RESULT(ans)
    IMPORT AbstractOrthopol1D_, DFP
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points and weights
  END FUNCTION Orthopol_GaussQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                          GaussRadauQuadrature@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Return the Gauss-Radau quadrature points and weights
!
! This abstract interface defines `GaussRadauQuadrature`.
! Each child type implements it and returns the Gauss-Radau points and
! weights for `obj`.
! A Gauss-Radau rule fixes one end point of the interval as a point.
! The argument `a` selects that end point.
! The result is a two-dimensional array.

ABSTRACT INTERFACE
  FUNCTION Orthopol_GaussRadauQuadrature(obj, a) RESULT(ans)
    IMPORT AbstractOrthopol1D_, DFP
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    REAL(DFP), INTENT(IN) :: a
    !! fixed end point, either `+1` or `-1`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points and weights
  END FUNCTION Orthopol_GaussRadauQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                          GaussLobattoQuadrature@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Return the Gauss-Lobatto quadrature points and weights
!
! This abstract interface defines `GaussLobattoQuadrature`.
! Each child type implements it and returns the Gauss-Lobatto points
! and weights for `obj`.
! A Gauss-Lobatto rule includes both end points of the interval.
! The result is a two-dimensional array.

ABSTRACT INTERFACE
  FUNCTION Orthopol_GaussLobattoQuadrature(obj) RESULT(ans)
    IMPORT AbstractOrthopol1D_, DFP
    CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
    !! orthogonal polynomial
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points and weights
  END FUNCTION Orthopol_GaussLobattoQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Set the parameters of the orthogonal polynomial
!
! This subroutine stores the order `n`, the recurrence coefficients,
! the scaling coefficients and the variable name in `obj`.
! It then builds the unique ID of `obj` from the string returned by
! `GetStringForUID`.
!
! @note
! `obj` must be a child type that implements `GetStringForUID`.
! @endnote
!
! Changes:
!   - 2026-12-15: The unique ID uses the new variable name, not the old
!
! Examples
!
! - [test 3](|classes|AbstractOrthopol1D/examples/Initiate_test_3.F90)
!   of `Initiate`, which calls this routine
!
! See also: [[Orthopol_GetStringForUID]]

INTERFACE
  MODULE PURE SUBROUTINE Orthopol_SetParam(obj, n, an_1, bn_1, sn_1, &
    & sn_2, varname)
    CLASS(AbstractOrthopol1D_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the polynomial
    REAL(DFP), INTENT(IN) :: an_1
    !! alpha recurrence coefficient
    REAL(DFP), INTENT(IN) :: bn_1
    !! beta recurrence coefficient
    REAL(DFP), INTENT(IN) :: sn_1
    !! scaling coefficient of the term of order `n-1`
    REAL(DFP), INTENT(IN) :: sn_2
    !! scaling coefficient of the term of order `n-2`
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! variable name, without trailing blanks
  END SUBROUTINE Orthopol_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractOrthopol1D_Class
