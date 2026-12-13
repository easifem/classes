!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Shear modulus from two other elastic constants
!
! GetShearModulus returns G from any two of E, lambda, nu and K. If G
! or mu is given, it returns that value.
!
! The material is E = 2.5, nu = 0.25, lambda = G = 1, K = 5/3. Every
! pair must give G = 1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: eh => e
USE GlobalData, ONLY: DFP
USE LinearElasticModelUtility, ONLY: GetShearModulus
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: E = 2.5_DFP, nu = 0.25_DFP, lambda = 1.0_DFP, &
                        G = 1.0_DFP, K = 5.0_DFP / 3.0_DFP

CALL eh%SetQuietMode(math%yes)

! Test 1: G or mu is given
CALL OK(ABS(GetShearModulus(G=G, nu=nu) - G) .LT. tol, "G given")
CALL OK(ABS(GetShearModulus(mu=G, nu=nu) - G) .LT. tol, "mu given")

! Test 2: pairs with K
CALL OK(ABS(GetShearModulus(K=K, E=E) - G) .LT. tol, "K and E")
CALL OK(ABS(GetShearModulus(K=K, lambda=lambda) - G) .LT. tol, &
        "K and lambda")
CALL OK(ABS(GetShearModulus(K=K, nu=nu) - G) .LT. tol, "K and nu")

! Test 3: other pairs
CALL OK(ABS(GetShearModulus(E=E, lambda=lambda) - G) .LT. tol, &
        "E and lambda")
CALL OK(ABS(GetShearModulus(E=E, nu=nu) - G) .LT. tol, "E and nu")
CALL OK(ABS(GetShearModulus(lambda=lambda, nu=nu) - G) .LT. tol, &
        "lambda and nu")

END PROGRAM main
