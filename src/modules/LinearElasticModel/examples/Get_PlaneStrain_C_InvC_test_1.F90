!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plane-strain elasticity and compliance matrices
!
! Get_PlaneStrain_C_InvC fills the 3 by 3 matrices C and invC (rows
! xx, yy, xy) of an isotropic material in plane strain. With E = 2.5
! and nu = 0.25 (lambda = 1, G = 1):
!
! - C = [[3, 1, 0], [1, 3, 0], [0, 0, 1]],
! - invC(1,1) = (1 - nu**2)/E = 0.375, invC(1,2) = -nu (1 + nu)/E
!   = -0.125, invC(3,3) = 1/G = 1.
!
! The tests check C, invC and C * invC = I. C and invC are 4 by 4 here
! to show that the routine sets the whole array, so the last row and
! column are zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModelUtility, ONLY: Get_PlaneStrain_C_InvC
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: C(4, 4), invC(4, 4), expected(3, 3), eye3(3, 3)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

C = -1.0_DFP
invC = -1.0_DFP
CALL Get_PlaneStrain_C_InvC(C=C, invC=invC, youngsModulus=2.5_DFP, &
                            nu=0.25_DFP)

expected = RESHAPE([3.0_DFP, 1.0_DFP, 0.0_DFP, &
                    1.0_DFP, 3.0_DFP, 0.0_DFP, &
                    0.0_DFP, 0.0_DFP, 1.0_DFP], [3, 3])

! Test 1: C
CALL OK(ALL(ABS(C(1:3, 1:3) - expected) .LT. tol), "C")
CALL OK(ALL(C(4, :) .EQ. 0.0_DFP) .AND. ALL(C(:, 4) .EQ. 0.0_DFP), &
        "C: rest is zero")

! Test 2: invC
CALL OK(ABS(invC(1, 1) - 0.375_DFP) .LT. tol, "invC(1,1)")
CALL OK(ABS(invC(1, 2) + 0.125_DFP) .LT. tol, "invC(1,2)")
CALL OK(ABS(invC(3, 3) - 1.0_DFP) .LT. tol, "invC(3,3)")

! Test 3: C * invC = I
eye3 = 0.0_DFP
DO ii = 1, 3
  eye3(ii, ii) = 1.0_DFP
END DO
CALL OK(ALL(ABS(MATMUL(C(1:3, 1:3), invC(1:3, 1:3)) - eye3) .LT. tol), &
        "C * invC = I")

END PROGRAM main
