!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Isotropic elasticity matrix for 1, 2 or 3 space dimensions
!
! The free routine GetC of LinearElasticModelUtility fills C for the
! space dimension nsd. The elastic constants are any two of E, G,
! lambda, mu, nu and K. Here E = 2.5 and nu = 0.25 (lambda = 1, G = 1).
!
! - nsd = 1: C(1,1) = E.
! - nsd = 2: the 3 by 3 plane-strain matrix by default, or the
!   plane-stress matrix with isPlaneStrain = .FALSE.
! - nsd = 3: the 6 by 6 matrix.
!
! The tests check C(1,1) and C(1,2) in each case.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModelUtility, ONLY: GetC
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: C(6, 6)

CALL e%SetQuietMode(math%yes)

! Test 1: nsd = 1
C = 0.0_DFP
CALL GetC(C=C, E=2.5_DFP, nu=0.25_DFP, nsd=1)
CALL OK(ABS(C(1, 1) - 2.5_DFP) .LT. tol, "nsd = 1: C(1,1) = E")

! Test 2: nsd = 2, plane strain (default)
C = 0.0_DFP
CALL GetC(C=C, E=2.5_DFP, nu=0.25_DFP, nsd=2)
CALL OK(ABS(C(1, 1) - 3.0_DFP) .LT. tol .AND. &
        ABS(C(1, 2) - 1.0_DFP) .LT. tol, "nsd = 2: plane strain")

! Test 3: nsd = 2, plane stress
C = 0.0_DFP
CALL GetC(C=C, E=2.5_DFP, nu=0.25_DFP, nsd=2, isPlaneStrain=math%no)
CALL OK(ABS(C(1, 1) - 8.0_DFP / 3.0_DFP) .LT. tol .AND. &
        ABS(C(1, 2) - 2.0_DFP / 3.0_DFP) .LT. tol, &
        "nsd = 2: plane stress")

! Test 4: nsd = 3
C = 0.0_DFP
CALL GetC(C=C, E=2.5_DFP, nu=0.25_DFP, nsd=3)
CALL OK(ABS(C(1, 1) - 3.0_DFP) .LT. tol .AND. &
        ABS(C(4, 4) - 1.0_DFP) .LT. tol, "nsd = 3")

END PROGRAM main
