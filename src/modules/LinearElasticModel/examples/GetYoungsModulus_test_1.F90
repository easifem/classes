!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Young's modulus from two other elastic constants
!
! GetYoungsModulus returns E from any two of G (or mu), lambda, nu and
! K. If E is given, it returns E. G and mu are the same constant.
!
! The material is E = 2.5, nu = 0.25, lambda = G = 1, K = 5/3. Every
! pair must give E = 2.5.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: eh => e
USE GlobalData, ONLY: DFP
USE LinearElasticModelUtility, ONLY: GetYoungsModulus
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: E = 2.5_DFP, nu = 0.25_DFP, lambda = 1.0_DFP, &
                        G = 1.0_DFP, K = 5.0_DFP / 3.0_DFP

CALL eh%SetQuietMode(math%yes)

! Test 1: E is given
CALL OK(ABS(GetYoungsModulus(E=E, nu=nu) - E) .LT. tol, "E given")

! Test 2: pairs with K
CALL OK(ABS(GetYoungsModulus(K=K, lambda=lambda) - E) .LT. tol, &
        "K and lambda")
CALL OK(ABS(GetYoungsModulus(K=K, G=G) - E) .LT. tol, "K and G")
CALL OK(ABS(GetYoungsModulus(K=K, mu=G) - E) .LT. tol, "K and mu")
CALL OK(ABS(GetYoungsModulus(K=K, nu=nu) - E) .LT. tol, "K and nu")

! Test 3: pairs with lambda
CALL OK(ABS(GetYoungsModulus(lambda=lambda, G=G) - E) .LT. tol, &
        "lambda and G")
CALL OK(ABS(GetYoungsModulus(lambda=lambda, mu=G) - E) .LT. tol, &
        "lambda and mu")
CALL OK(ABS(GetYoungsModulus(lambda=lambda, nu=nu) - E) .LT. tol, &
        "lambda and nu")

! Test 4: G or mu with nu
CALL OK(ABS(GetYoungsModulus(G=G, nu=nu) - E) .LT. tol, "G and nu")
CALL OK(ABS(GetYoungsModulus(mu=G, nu=nu) - E) .LT. tol, "mu and nu")

END PROGRAM main
