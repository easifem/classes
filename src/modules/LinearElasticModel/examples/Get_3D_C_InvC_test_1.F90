!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: 3D isotropic elasticity and compliance matrices
!
! Get_3D_C_InvC fills the 6 by 6 matrix C and its inverse invC of an
! isotropic material from E and nu. With E = 2.5 and nu = 0.25,
! lambda = 1 and G = 1, so:
!
! - C(1,1) = lambda + 2G = 3, C(1,2) = lambda = 1, C(4,4) = G = 1,
! - invC(1,1) = 1/E = 0.4, invC(1,2) = -nu/E = -0.1, invC(4,4) = 1/G.
!
! The tests check these entries, the symmetry of C and C * invC = I.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModelUtility, ONLY: Get_3D_C_InvC
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: C(6, 6), invC(6, 6), eye6(6, 6)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

CALL Get_3D_C_InvC(C=C, invC=invC, youngsModulus=2.5_DFP, nu=0.25_DFP)

! Test 1: entries of C
CALL OK(ABS(C(1, 1) - 3.0_DFP) .LT. tol .AND. &
        ABS(C(3, 3) - 3.0_DFP) .LT. tol, "C diagonal normal")
CALL OK(ABS(C(1, 2) - 1.0_DFP) .LT. tol, "C(1,2)")
CALL OK(ABS(C(4, 4) - 1.0_DFP) .LT. tol .AND. &
        ABS(C(6, 6) - 1.0_DFP) .LT. tol, "C diagonal shear")
CALL OK(ALL(ABS(C - TRANSPOSE(C)) .LT. tol), "C is symmetric")

! Test 2: entries of invC
CALL OK(ABS(invC(1, 1) - 0.4_DFP) .LT. tol, "invC(1,1)")
CALL OK(ABS(invC(1, 2) + 0.1_DFP) .LT. tol, "invC(1,2)")
CALL OK(ABS(invC(4, 4) - 1.0_DFP) .LT. tol, "invC(4,4)")

! Test 3: C * invC = I
eye6 = 0.0_DFP
DO ii = 1, 6
  eye6(ii, ii) = 1.0_DFP
END DO
CALL OK(ALL(ABS(MATMUL(C, invC) - eye6) .LT. tol), "C * invC = I")

END PROGRAM main
