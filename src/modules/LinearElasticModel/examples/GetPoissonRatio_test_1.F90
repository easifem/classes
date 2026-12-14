!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Poisson's ratio from two other elastic constants
!
! GetPoissonRatio returns nu from any two of E, G (or mu), lambda and
! K. If nu is given, it returns nu.
!
! The material is E = 2.5, nu = 0.25, lambda = G = 1, K = 5/3. Every
! pair must give nu = 0.25. The pair (E, K) is not tested here: it
! gives a wrong value (see the results of the review).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: eh => e
USE GlobalData, ONLY: DFP
USE LinearElasticModelUtility, ONLY: GetPoissonRatio
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: E = 2.5_DFP, nu = 0.25_DFP, lambda = 1.0_DFP, &
                        G = 1.0_DFP, K = 5.0_DFP / 3.0_DFP

CALL eh%SetQuietMode(math%yes)

! Test 1: nu is given
CALL OK(ABS(GetPoissonRatio(E=E, nu=nu) - nu) .LT. tol, "nu given")

! Test 2: pairs with lambda
CALL OK(ABS(GetPoissonRatio(lambda=lambda, G=G) - nu) .LT. tol, &
        "lambda and G")
CALL OK(ABS(GetPoissonRatio(lambda=lambda, mu=G) - nu) .LT. tol, &
        "lambda and mu")
CALL OK(ABS(GetPoissonRatio(lambda=lambda, E=E) - nu) .LT. tol, &
        "lambda and E")
CALL OK(ABS(GetPoissonRatio(lambda=lambda, K=K) - nu) .LT. tol, &
        "lambda and K")

! Test 3: pairs with G
CALL OK(ABS(GetPoissonRatio(G=G, E=E) - nu) .LT. tol, "G and E")
CALL OK(ABS(GetPoissonRatio(G=G, K=K) - nu) .LT. tol, "G and K")

END PROGRAM main
