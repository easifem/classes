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

SUBMODULE(AbstractOrthopol1D_Class) GetMethods
USE BaseMethod
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                            GetJn1Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_GetJn1Pointer
  IF( ASSOCIATED( obj%Jn_1 ) ) THEN
    ans => obj%Jn_1
  ELSE
    ans => NULL()
  END IF
END PROCEDURE Orthopol_GetJn1Pointer

!----------------------------------------------------------------------------
!                                                            GetJn2Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_GetJn2Pointer
  IF( ASSOCIATED( obj%Jn_2 ) ) THEN
    ans => obj%Jn_2
  ELSE
    ans => NULL()
  END IF
END PROCEDURE Orthopol_GetJn2Pointer

!----------------------------------------------------------------------------
!                                                                 GetOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_GetOrder
  ans = obj%n
END PROCEDURE Orthopol_GetOrder

!----------------------------------------------------------------------------
!                                                                 Eval
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_EvalScalar
  REAL(DFP) :: Jn_1
  CALL EvalRecurrence(obj=obj, x=x, Jn=ans, Jn_1=Jn_1)
END PROCEDURE Orthopol_EvalScalar

!----------------------------------------------------------------------------
!                                                            EvalRecurrence
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Values of the polynomial of order n and of order n-1
!
! Orthopol_EvalScalar is elemental, so the recursion is done here.
! The recursion follows only Jn_1. Each call returns two values, so it
! visits every polynomial of the chain once.

RECURSIVE PURE SUBROUTINE EvalRecurrence(obj, x, Jn, Jn_1)
  CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
  !! orthogonal polynomial of order n
  REAL(DFP), INTENT(IN) :: x
  !! point at which to evaluate
  REAL(DFP), INTENT(OUT) :: Jn
  !! value of the polynomial of order n at x
  REAL(DFP), INTENT(OUT) :: Jn_1
  !! value of the polynomial of order n-1 at x

  REAL(DFP) :: Jn_2

  Jn_1 = 0.0_DFP

  SELECT CASE (obj%n)
  CASE (-1_I4B)
    Jn = obj%Pm1(x=x)

  CASE (0_I4B)
    Jn = obj%P0(x=x)
    Jn_1 = obj%Pm1(x=x)

  CASE DEFAULT
    Jn_2 = 0.0_DFP
    IF (ASSOCIATED(obj%Jn_1)) THEN
      CALL EvalRecurrence(obj=obj%Jn_1, x=x, Jn=Jn_1, Jn_1=Jn_2)
    END IF

    Jn = (x - obj%an_1) * obj%sn_1 * Jn_1 - obj%bn_1 * obj%sn_2 * Jn_2
  END SELECT
END SUBROUTINE EvalRecurrence

!----------------------------------------------------------------------------
!                                                                BasisEval
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_BasisEvalScalar
  REAL(DFP) :: xx(1), vals(1, obj%n + 1)

  xx(1) = x
  CALL BasisEvalRecurrence(obj=obj, x=xx, ans=vals)
  ans = vals(1, :)
END PROCEDURE Orthopol_BasisEvalScalar

!----------------------------------------------------------------------------
!                                                                BasisEval
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_BasisEvalVector
  CALL BasisEvalRecurrence(obj=obj, x=x, ans=ans)
END PROCEDURE Orthopol_BasisEvalVector

!----------------------------------------------------------------------------
!                                                       BasisEvalRecurrence
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Values of the polynomials of order 0 to n
!
! The recursion goes down the Jn_1 chain to order 0. On the way back each
! polynomial fills its own column with its own coefficients.
! For a negative order there is no column, so nothing is written.

RECURSIVE PURE SUBROUTINE BasisEvalRecurrence(obj, x, ans)
  CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
  !! orthogonal polynomial of order n
  REAL(DFP), INTENT(IN) :: x(:)
  !! points at which to evaluate
  REAL(DFP), INTENT(INOUT) :: ans(:, 0:)
  !! column k holds the polynomial of order k, columns 0 to n are written

  SELECT CASE (obj%n)
  CASE (:-1_I4B)
    RETURN

  CASE (0_I4B)
    ans(:, 0) = obj%P0(x)

  CASE (1_I4B)
    CALL BasisEvalRecurrence(obj=obj%Jn_1, x=x, ans=ans)
    ans(:, 1) = (x - obj%an_1) * obj%sn_1 * ans(:, 0) &
                - obj%bn_1 * obj%sn_2 * obj%Pm1(x)

  CASE DEFAULT
    CALL BasisEvalRecurrence(obj=obj%Jn_1, x=x, ans=ans)
    ans(:, obj%n) = (x - obj%an_1) * obj%sn_1 * ans(:, obj%n - 1) &
                    - obj%bn_1 * obj%sn_2 * ans(:, obj%n - 2)
  END SELECT
END SUBROUTINE BasisEvalRecurrence

!----------------------------------------------------------------------------
!                                                                 Eval
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_P0
  ans = 1.0_DFP
END PROCEDURE Orthopol_P0

!----------------------------------------------------------------------------
!                                                                 Eval
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_Pm1
  ans = 0.0_DFP
END PROCEDURE Orthopol_Pm1

!----------------------------------------------------------------------------
!                                                                 Eval
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_dP0
  ans = 0.0_DFP
END PROCEDURE Orthopol_dP0

!----------------------------------------------------------------------------
!                                                                 Eval
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_dPm1
  ans = 0.0_DFP
END PROCEDURE Orthopol_dPm1

!----------------------------------------------------------------------------
!                                                              EvalGradient
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_EvalGradientScalar
  REAL(DFP) :: Jn, Jn_1, dJn_1
  CALL EvalGradientRecurrence(obj=obj, x=x, Jn=Jn, Jn_1=Jn_1, dJn=ans, &
                              dJn_1=dJn_1)
END PROCEDURE Orthopol_EvalGradientScalar

!----------------------------------------------------------------------------
!                                                    EvalGradientRecurrence
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Values and derivatives of the polynomials of order n and n-1
!
! Orthopol_EvalGradientScalar is elemental, so the recursion is done
! here. The recursion follows only Jn_1. Each call returns the values of
! two orders, so it visits every polynomial of the chain once.

RECURSIVE PURE SUBROUTINE EvalGradientRecurrence(obj, x, Jn, Jn_1, &
                                                 dJn, dJn_1)
  CLASS(AbstractOrthopol1D_), INTENT(IN) :: obj
  !! orthogonal polynomial of order n
  REAL(DFP), INTENT(IN) :: x
  !! point at which to evaluate
  REAL(DFP), INTENT(OUT) :: Jn
  !! value of the polynomial of order n at x
  REAL(DFP), INTENT(OUT) :: Jn_1
  !! value of the polynomial of order n-1 at x
  REAL(DFP), INTENT(OUT) :: dJn
  !! derivative of the polynomial of order n at x
  REAL(DFP), INTENT(OUT) :: dJn_1
  !! derivative of the polynomial of order n-1 at x

  REAL(DFP) :: Jn_2, dJn_2, r1, r2

  Jn_1 = 0.0_DFP
  dJn_1 = 0.0_DFP

  SELECT CASE (obj%n)
  CASE (-1_I4B)
    Jn = obj%Pm1(x=x)
    dJn = obj%dPm1(x=x)

  CASE (0_I4B)
    Jn = obj%P0(x=x)
    Jn_1 = obj%Pm1(x=x)
    dJn = obj%dP0(x=x)
    dJn_1 = obj%dPm1(x=x)

  CASE DEFAULT
    Jn_2 = 0.0_DFP
    dJn_2 = 0.0_DFP
    IF (ASSOCIATED(obj%Jn_1)) THEN
      CALL EvalGradientRecurrence(obj=obj%Jn_1, x=x, Jn=Jn_1, Jn_1=Jn_2, &
                                  dJn=dJn_1, dJn_1=dJn_2)
    END IF

    r1 = (x - obj%an_1) * obj%sn_1
    r2 = obj%bn_1 * obj%sn_2
    Jn = r1 * Jn_1 - r2 * Jn_2
    dJn = r1 * dJn_1 - r2 * dJn_2 + obj%sn_1 * Jn_1
  END SELECT
END SUBROUTINE EvalGradientRecurrence

!----------------------------------------------------------------------------
!                                                          BasisEvalGradient
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_BasisEvalGradientScalar
  REAL(DFP) :: Jn, Jn_1, Jn_2, dJn_1, dJn_2, r1, r2
  INTEGER(I4B) :: ii

  ALLOCATE (ans(obj%n + 1))

  ! Order -1 has no basis polynomial, so the result has size 0
  IF (obj%n .LT. 0_I4B) RETURN

  Jn_1 = obj%P0(x)
  Jn_2 = obj%Pm1(x)
  dJn_1 = obj%dP0(x)
  dJn_2 = obj%dPm1(x)
  ans(1) = dJn_1

  DO ii = 2, obj%n + 1
    r1 = (x - coeff(ii - 2, 1)) * scale(ii - 2, 1)
    r2 = coeff(ii - 2, 2) * scale(ii - 2, 2)

    ans(ii) = r1 * dJn_1 - r2 * dJn_2 + scale(ii - 2, 1) * Jn_1
    dJn_2 = dJn_1
    dJn_1 = ans(ii)

    Jn = r1 * Jn_1 - r2 * Jn_2
    Jn_2 = Jn_1
    Jn_1 = Jn
  END DO
END PROCEDURE Orthopol_BasisEvalGradientScalar

!----------------------------------------------------------------------------
!                                                         BasisEvalGradient
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_BasisEvalGradientVector
  REAL(DFP), DIMENSION(SIZE(x)) :: Jn, Jn_1, Jn_2, dJn_1, dJn_2, r1
  REAL(DFP) :: r2
  INTEGER(I4B) :: ii

  ALLOCATE (ans(SIZE(x), obj%n + 1))

  ! Order -1 has no basis polynomial, so the result has no columns
  IF (obj%n .LT. 0_I4B) RETURN

  Jn_1 = obj%P0(x)
  Jn_2 = obj%Pm1(x)
  dJn_1 = obj%dP0(x)
  dJn_2 = obj%dPm1(x)
  ans(:, 1) = dJn_1

  DO ii = 2, obj%n + 1
    r1 = (x - coeff(ii - 2, 1)) * scale(ii - 2, 1)
    r2 = coeff(ii - 2, 2) * scale(ii - 2, 2)

    ans(:, ii) = r1 * dJn_1 - r2 * dJn_2 + scale(ii - 2, 1) * Jn_1
    dJn_2 = dJn_1
    dJn_1 = ans(:, ii)

    Jn = r1 * Jn_1 - r2 * Jn_2
    Jn_2 = Jn_1
    Jn_1 = Jn
  END DO
END PROCEDURE Orthopol_BasisEvalGradientVector

!----------------------------------------------------------------------------
!                                                         GetStringToDisplay
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_GetStringToDisplay
  INTEGER( I4B ) :: n_1, n_2
  !!
  IF( obj%n .EQ. 0 ) THEN
    ans = "P_0( " // obj%varname%chars() // " ) = 1"
  ELSEIF( obj%n .EQ. -1 ) THEN
    ans = ""
  ELSEIF( obj%n .EQ. 1 ) THEN
    ans = "P_1( " // obj%varname%chars() // " ) = " // &
    & "( " // obj%varname%chars() // "-" // &
    & TRIM(STR(n=obj%an_1, fm="(f0.3)")) // " )* " // &
    & TRIM(STR( n=obj%sn_1, fm="(f0.3)")) // "* P_0"
  ELSE
    !!
    IF( ASSOCIATED( obj%Jn_1 ) ) THEN
      n_1 = obj%Jn_1%n
    ELSE
      n_1 = 0
    END IF
    !!
    IF( ASSOCIATED( obj%Jn_2 ) ) THEN
      n_2 = obj%Jn_2%n
    ELSE
      n_2 = 0
    END IF
    !!
    ans = "P_" // TRIM( STR( obj%n ) ) // "( " //  &
      & obj%varname%chars() // " ) = " //&
      & "( " // obj%varname%chars() // "-" // &
      & TRIM(STR(n=obj%an_1, fm="(f0.3)")) // &
      & " )* " // TRIM(STR( n=obj%sn_1, fm="(f0.3)")) //&
      &  "* P_" // &
      & TRIM( STR( n_1 ) ) // &
      & "( " //  obj%varname%chars() // " ) - " // &
      & TRIM( STR( n=obj%bn_1, fm="(f0.3)") ) // &
      & "* " // TRIM(STR( n=obj%sn_2, fm="(f0.3)")) //&
      & "* P_" // TRIM( STR( n_2 ) ) // &
      & "( " //  obj%varname%chars() // " )"
  END IF
END PROCEDURE Orthopol_GetStringToDisplay

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE GetMethods