!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plane-stress elasticity and compliance matrices
!
! Get_PlaneStress_C_InvC fills the 3 by 3 matrices C and invC (rows
! xx, yy, xy) of an isotropic material in plane stress. With E = 2.5
! and nu = 0.25 (G = 1):
!
! - C(1,1) = E/(1 - nu**2) = 8/3, C(1,2) = nu C(1,1) = 2/3,
!   C(3,3) = G = 1,
! - invC(1,1) = 1/E = 0.4, invC(1,2) = -nu/E = -0.1, invC(3,3) = 1/G.
!
! The tests check these entries and C * invC = I.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModelUtility, ONLY: Get_PlaneStress_C_InvC
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: C(3, 3), invC(3, 3), eye3(3, 3)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

CALL Get_PlaneStress_C_InvC(C=C, invC=invC, youngsModulus=2.5_DFP, &
                            nu=0.25_DFP)

! Test 1: C
CALL OK(ABS(C(1, 1) - 8.0_DFP / 3.0_DFP) .LT. tol, "C(1,1)")
CALL OK(ABS(C(1, 2) - 2.0_DFP / 3.0_DFP) .LT. tol, "C(1,2)")
CALL OK(ABS(C(3, 3) - 1.0_DFP) .LT. tol, "C(3,3)")
CALL OK(ABS(C(1, 3)) .LT. tol, "C(1,3)")

! Test 2: invC
CALL OK(ABS(invC(1, 1) - 0.4_DFP) .LT. tol, "invC(1,1)")
CALL OK(ABS(invC(1, 2) + 0.1_DFP) .LT. tol, "invC(1,2)")
CALL OK(ABS(invC(3, 3) - 1.0_DFP) .LT. tol, "invC(3,3)")

! Test 3: C * invC = I
eye3 = 0.0_DFP
DO ii = 1, 3
  eye3(ii, ii) = 1.0_DFP
END DO
CALL OK(ALL(ABS(MATMUL(C, invC) - eye3) .LT. tol), "C * invC = I")

END PROGRAM main
