!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get and evaluate the basis polynomials of a 2D Lagrange space
!
! obj%GetBasis(i) of LagrangeSpace2D_ returns a copy of the ith Lagrange
! polynomial. Call EvalScalar(x, y) on the copy to evaluate it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle
USE Lagrange2D_Class, ONLY: Lagrange2D_
USE LagrangeSpace2D_Class, ONLY: LagrangeSpace2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(LagrangeSpace2D_) :: obj
TYPE(Lagrange2D_) :: basis

CALL e%SetQuietMode(math%yes)

! Test 1: linear triangle, the basis is 1 - x - y, x and y
BLOCK
  REAL(DFP) :: x(2, 3), val

  x = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [2, 3])
  CALL obj%Initiate(x=x, order=1_I4B, varname1="x", varname2="y", &
                    elemType=Triangle)

  basis = obj%GetBasis(1_I4B)
  val = basis%EvalScalar(0.2_DFP, 0.3_DFP)
  CALL OK(ABS(val - 0.5_DFP) .LT. tol, "N1(0.2, 0.3) is 0.5")

  basis = obj%GetBasis(2_I4B)
  val = basis%EvalScalar(0.2_DFP, 0.3_DFP)
  CALL OK(ABS(val - 0.2_DFP) .LT. tol, "N2(0.2, 0.3) is 0.2")

  basis = obj%GetBasis(3_I4B)
  val = basis%EvalScalar(0.2_DFP, 0.3_DFP)
  CALL OK(ABS(val - 0.3_DFP) .LT. tol, "N3(0.2, 0.3) is 0.3")
END BLOCK

! Test 2: order 2 triangle, Ni(xj) = delta_ij
BLOCK
  REAL(DFP) :: x(2, 6), val, expected
  INTEGER(I4B) :: ii, jj
  LOGICAL :: isok

  x = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, &
               0.5_DFP, 0.0_DFP, 0.5_DFP, 0.5_DFP, 0.0_DFP, 0.5_DFP], &
              [2, 6])
  CALL obj%Initiate(x=x, order=2_I4B, varname1="x", varname2="y", &
                    elemType=Triangle)

  isok = .TRUE.
  DO ii = 1, obj%GetTotalBasis()
    basis = obj%GetBasis(ii)
    DO jj = 1, 6
      expected = MERGE(1.0_DFP, 0.0_DFP, ii .EQ. jj)
      val = basis%EvalScalar(x(1, jj), x(2, jj))
      isok = isok .AND. ABS(val - expected) .LT. tol
    END DO
  END DO
  CALL OK(isok, "Ni(xj) = delta_ij")
END BLOCK

! Test 3: the result is a copy, so it outlives the space.
! On the order 2 triangle N4 is 4 x (1 - x - y).
BLOCK
  REAL(DFP) :: val

  basis = obj%GetBasis(4_I4B)
  CALL obj%Deallocate()
  val = basis%EvalScalar(0.2_DFP, 0.3_DFP)
  CALL OK(ABS(val - 0.4_DFP) .LT. tol, "N4(0.2, 0.3) is 0.4")
END BLOCK

CALL basis%DEALLOCATE()
END PROGRAM main
