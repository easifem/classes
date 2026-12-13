!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plane-stress elasticity matrix from two elastic constants
!
! GetPlaneStressC fills the 3 by 3 plane-stress matrix C from any two
! elastic constants. The material is E = 2.5, nu = 0.25, so
! lambda = mu = 1 and C(1,1) = 8/3, C(1,2) = 2/3, C(3,3) = 1.
!
! The tests check that (E, nu) and (lambda, mu) give this matrix.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModelUtility, ONLY: GetPlaneStressC
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: C(3, 3), expected(3, 3)

CALL e%SetQuietMode(math%yes)

expected = RESHAPE([8.0_DFP, 2.0_DFP, 0.0_DFP, &
                    2.0_DFP, 8.0_DFP, 0.0_DFP, &
                    0.0_DFP, 0.0_DFP, 3.0_DFP], [3, 3]) / 3.0_DFP

! Test 1: E and nu
CALL GetPlaneStressC(C=C, E=2.5_DFP, nu=0.25_DFP)
CALL OK(ALL(ABS(C - expected) .LT. tol), "E and nu")

! Test 2: lambda and mu
CALL GetPlaneStressC(C=C, lambda=1.0_DFP, mu=1.0_DFP)
CALL OK(ALL(ABS(C - expected) .LT. tol), "lambda and mu")

END PROGRAM main
