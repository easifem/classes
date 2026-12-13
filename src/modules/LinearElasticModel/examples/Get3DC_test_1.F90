!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: 3D isotropic elasticity matrix from two elastic constants
!
! Get3DC fills the 6 by 6 matrix C from any two elastic constants. It
! first computes E and nu with GetYoungsModulus and GetPoissonRatio.
! The material is E = 2.5, nu = 0.25, so lambda = mu = 1 and
! K = 5/3. C(1,1) = 3, C(1,2) = 1, C(4,4) = 1.
!
! The tests check that (E, nu), (lambda, mu) and (K, mu) all give the
! same C as Get_3D_C_InvC.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModelUtility, ONLY: Get3DC
USE LinearElasticModelUtility, ONLY: Get_3D_C_InvC
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: K = 5.0_DFP / 3.0_DFP
REAL(DFP) :: C(6, 6), C0(6, 6), invC0(6, 6)

CALL e%SetQuietMode(math%yes)

CALL Get_3D_C_InvC(C=C0, invC=invC0, youngsModulus=2.5_DFP, &
                   nu=0.25_DFP)

! Test 1: E and nu
CALL Get3DC(C=C, E=2.5_DFP, nu=0.25_DFP)
CALL OK(ALL(ABS(C - C0) .LT. tol), "E and nu")

! Test 2: lambda and mu
CALL Get3DC(C=C, lambda=1.0_DFP, mu=1.0_DFP)
CALL OK(ALL(ABS(C - C0) .LT. tol), "lambda and mu")

! Test 3: K and mu
CALL Get3DC(C=C, K=K, mu=1.0_DFP)
CALL OK(ALL(ABS(C - C0) .LT. tol), "K and mu")

! Test 4: entries
CALL OK(ABS(C(1, 1) - 3.0_DFP) .LT. tol .AND. &
        ABS(C(1, 2) - 1.0_DFP) .LT. tol .AND. &
        ABS(C(4, 4) - 1.0_DFP) .LT. tol, "entries of C")

END PROGRAM main
