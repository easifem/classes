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

SUBMODULE(AbstractOrthopolSpace1D_Class) Methods
USE BaseMethod
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_Deallocate
obj%domain = [-1.0, 1.0]
END PROCEDURE Orthopol_Deallocate

!----------------------------------------------------------------------------
!                                                                SetParam
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_SetParam
IF (PRESENT(domain)) obj%domain = domain
END PROCEDURE Orthopol_SetParam

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_Display
CALL Display(msg, unitno=unitno)
CALL Display(obj%domain, "domain=", unitno=unitno)
END PROCEDURE Orthopol_Display

!----------------------------------------------------------------------------
!                                                    OrthopolDerivativeTable
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Derivatives of order k of the polynomials of orders 0 to n
!
! All evaluation methods of this type use this routine. It starts from
! P_0 = 1 and uses the recurrence of GetRecurrenceCoeff2, differentiated
! m times, for m = 0, 1, ..., k:
!
! P_{j+1}^(m) = (a_j x + b_j) P_j^(m) + m a_j P_j^(m-1) - c_j P_{j-1}^(m)

PURE SUBROUTINE OrthopolDerivativeTable(obj, n, x, k, ans)
  CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
  !! orthogonal polynomial space
  INTEGER(I4B), INTENT(IN) :: n
  !! highest order of the polynomials
  REAL(DFP), INTENT(IN) :: x(:)
  !! points of evaluation
  INTEGER(I4B), INTENT(IN) :: k
  !! order of the derivative, 0 gives the values
  REAL(DFP), INTENT(INOUT) :: ans(:, 0:)
  !! ans(i, j) is for the polynomial of order j at x(i)

  REAL(DFP) :: abc(0:n - 1, 3), lower(SIZE(x), 0:n)
  INTEGER(I4B) :: jj, mm

  IF (n .LT. 0_I4B) RETURN
  IF (n .GT. 0_I4B) abc = obj%GetRecurrenceCoeff2(n=n)

  lower = 0.0_DFP

  DO mm = 0, k
    ans(:, 0) = 0.0_DFP
    IF (mm .EQ. 0_I4B) ans(:, 0) = 1.0_DFP

    DO jj = 0, n - 1
      ans(:, jj + 1) = (abc(jj, 1) * x + abc(jj, 2)) * ans(:, jj) &
                       + REAL(mm, DFP) * abc(jj, 1) * lower(:, jj)
      IF (jj .GT. 0_I4B) THEN
        ans(:, jj + 1) = ans(:, jj + 1) - abc(jj, 3) * ans(:, jj - 1)
      END IF
    END DO

    lower = ans
  END DO
END SUBROUTINE OrthopolDerivativeTable

!----------------------------------------------------------------------------
!                                                                     EvalAll
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_EvalAll1
REAL(DFP) :: table(1, 0:n)
CALL OrthopolDerivativeTable(obj=obj, n=n, x=[x], k=0_I4B, ans=table)
ans = table(1, :)
END PROCEDURE Orthopol_EvalAll1

!----------------------------------------------------------------------------
!                                                                     EvalAll
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_EvalAll2
CALL OrthopolDerivativeTable(obj=obj, n=n, x=x, k=0_I4B, ans=ans)
END PROCEDURE Orthopol_EvalAll2

!----------------------------------------------------------------------------
!                                                                       Eval
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_Eval1
REAL(DFP) :: table(1, 0:n)
CALL OrthopolDerivativeTable(obj=obj, n=n, x=[x], k=0_I4B, ans=table)
ans = table(1, n)
END PROCEDURE Orthopol_Eval1

!----------------------------------------------------------------------------
!                                                                       Eval
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_Eval2
REAL(DFP) :: table(SIZE(x), 0:n)
CALL OrthopolDerivativeTable(obj=obj, n=n, x=x, k=0_I4B, ans=table)
ans = table(:, n)
END PROCEDURE Orthopol_Eval2

!----------------------------------------------------------------------------
!                                                                    EvalSum
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_EvalSum1
REAL(DFP) :: table(1, 0:n)
CALL OrthopolDerivativeTable(obj=obj, n=n, x=[x], k=0_I4B, ans=table)
ans = DOT_PRODUCT(table(1, :), coeff)
END PROCEDURE Orthopol_EvalSum1

!----------------------------------------------------------------------------
!                                                                    EvalSum
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_EvalSum2
REAL(DFP) :: table(SIZE(x), 0:n)
CALL OrthopolDerivativeTable(obj=obj, n=n, x=x, k=0_I4B, ans=table)
ans = MATMUL(table, coeff)
END PROCEDURE Orthopol_EvalSum2

!----------------------------------------------------------------------------
!                                                            GradientEvalAll
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_GradientEvalAll1
REAL(DFP) :: table(1, 0:n)
CALL OrthopolDerivativeTable(obj=obj, n=n, x=[x], k=1_I4B, ans=table)
ans = table(1, :)
END PROCEDURE Orthopol_GradientEvalAll1

!----------------------------------------------------------------------------
!                                                            GradientEvalAll
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_GradientEvalAll2
CALL OrthopolDerivativeTable(obj=obj, n=n, x=x, k=1_I4B, ans=ans)
END PROCEDURE Orthopol_GradientEvalAll2

!----------------------------------------------------------------------------
!                                                               GradientEval
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_GradientEval1
REAL(DFP) :: table(1, 0:n)
CALL OrthopolDerivativeTable(obj=obj, n=n, x=[x], k=1_I4B, ans=table)
ans = table(1, n)
END PROCEDURE Orthopol_GradientEval1

!----------------------------------------------------------------------------
!                                                               GradientEval
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_GradientEval2
REAL(DFP) :: table(SIZE(x), 0:n)
CALL OrthopolDerivativeTable(obj=obj, n=n, x=x, k=1_I4B, ans=table)
ans = table(:, n)
END PROCEDURE Orthopol_GradientEval2

!----------------------------------------------------------------------------
!                                                            GradientEvalSum
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_GradientEvalSum1
REAL(DFP) :: table(1, 0:n)
CALL OrthopolDerivativeTable(obj=obj, n=n, x=[x], k=1_I4B, ans=table)
ans = DOT_PRODUCT(table(1, :), coeff)
END PROCEDURE Orthopol_GradientEvalSum1

!----------------------------------------------------------------------------
!                                                            GradientEvalSum
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_GradientEvalSum2
REAL(DFP) :: table(SIZE(x), 0:n)
CALL OrthopolDerivativeTable(obj=obj, n=n, x=x, k=1_I4B, ans=table)
ans = MATMUL(table, coeff)
END PROCEDURE Orthopol_GradientEvalSum2

!----------------------------------------------------------------------------
!                                                            GradientEvalSum
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_GradientEvalSum3
REAL(DFP) :: table(1, 0:n)
CALL OrthopolDerivativeTable(obj=obj, n=n, x=[x], k=k, ans=table)
ans = DOT_PRODUCT(table(1, :), coeff)
END PROCEDURE Orthopol_GradientEvalSum3

!----------------------------------------------------------------------------
!                                                            GradientEvalSum
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_GradientEvalSum4
REAL(DFP) :: table(SIZE(x), 0:n)
CALL OrthopolDerivativeTable(obj=obj, n=n, x=x, k=k, ans=table)
ans = MATMUL(table, coeff)
END PROCEDURE Orthopol_GradientEvalSum4

!----------------------------------------------------------------------------
!                                                                  Transform
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_Transform1
REAL(DFP) :: table(0:n, 0:n)
INTEGER(I4B) :: jj

CALL OrthopolDerivativeTable(obj=obj, n=n, x=x, k=0_I4B, ans=table)

! The norm is computed with the same rule. This is needed for the order n
! with Gauss-Lobatto points, which do not integrate P_n**2 exactly.
DO jj = 0, n
  ans(jj) = SUM(w * table(:, jj) * coeff) / SUM(w * table(:, jj)**2)
END DO
END PROCEDURE Orthopol_Transform1

!----------------------------------------------------------------------------
!                                                                  Transform
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_Transform2
REAL(DFP) :: quad(0:n, 2), vals(0:n)
INTEGER(I4B) :: ii

quad = obj%GetQuadrature(n=n + 1_I4B, quadType=quadType)

DO ii = 0, n
  vals(ii) = f(0.5_DFP * (x1 + x2) + 0.5_DFP * (x2 - x1) * quad(ii, 1))
END DO

ans = obj%Transform(n=n, coeff=vals, x=quad(:, 1), w=quad(:, 2), &
                    quadType=quadType)
END PROCEDURE Orthopol_Transform2

!----------------------------------------------------------------------------
!                                                               InvTransform
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_InvTransform1
ans = obj%EvalSum(n=n, x=x, coeff=coeff)
END PROCEDURE Orthopol_InvTransform1

!----------------------------------------------------------------------------
!                                                               InvTransform
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_InvTransform2
ans = obj%EvalSum(n=n, x=x, coeff=coeff)
END PROCEDURE Orthopol_InvTransform2

!----------------------------------------------------------------------------
!                                                              GradientCoeff
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_GradientCoeff
REAL(DFP) :: abc(0:n - 1, 3), dmat(0:n, 0:n), fac
INTEGER(I4B) :: ii, jj

IF (n .GT. 0_I4B) abc = obj%GetRecurrenceCoeff2(n=n)

! Column jj of dmat holds the expansion coefficients of P_jj'. They follow
! from the differentiated recurrence:
! P_{j+1}' = a_j P_j + (a_j x + b_j) P_j' - c_j P_{j-1}'
dmat = 0.0_DFP
DO jj = 0, n - 1
  dmat(:, jj + 1) = abc(jj, 2) * dmat(:, jj)
  IF (jj .GT. 0_I4B) THEN
    dmat(:, jj + 1) = dmat(:, jj + 1) - abc(jj, 3) * dmat(:, jj - 1)
  END IF
  dmat(jj, jj + 1) = dmat(jj, jj + 1) + abc(jj, 1)

  ! x P_i = (P_{i+1} - b_i P_i + c_i P_{i-1}) / a_i
  DO ii = 0, jj - 1
    fac = abc(jj, 1) * dmat(ii, jj) / abc(ii, 1)
    dmat(ii + 1, jj + 1) = dmat(ii + 1, jj + 1) + fac
    dmat(ii, jj + 1) = dmat(ii, jj + 1) - fac * abc(ii, 2)
    IF (ii .GT. 0_I4B) THEN
      dmat(ii - 1, jj + 1) = dmat(ii - 1, jj + 1) + fac * abc(ii, 3)
    END IF
  END DO
END DO

ans = MATMUL(dmat, coeff)
END PROCEDURE Orthopol_GradientCoeff

!----------------------------------------------------------------------------
!                                                                    DMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE Orthopol_DMatrix
REAL(DFP) :: pp(0:n)
INTEGER(I4B) :: ii, jj

! pp(i) is the product of x(i) - x(j) over all j other than i
pp = 1.0_DFP
DO jj = 0, n
  DO ii = 0, n
    IF (ii .NE. jj) pp(ii) = pp(ii) * (x(ii) - x(jj))
  END DO
END DO

ans = 0.0_DFP
DO jj = 0, n
  DO ii = 0, n
    IF (ii .NE. jj) ans(ii, jj) = pp(ii) / (pp(jj) * (x(ii) - x(jj)))
  END DO
END DO

! The derivative of a constant is zero, so each row sums to zero
DO ii = 0, n
  ans(ii, ii) = -SUM(ans(ii, :))
END DO
END PROCEDURE Orthopol_DMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
