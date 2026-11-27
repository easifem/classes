!> author: Shion Shimizu
! date: 2026-11-27
! summary: Poisson ratio from two elastic constants
!
! E = 150 and nu = 0.25 give K = 100, G = 60 and lambda = 60. Every pair
! of lambda, G (or mu), E and K gives nu = 0.25. A given nu comes back
! unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModelUtility, ONLY: GetPoissonRatio
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: EE = 150.0_DFP, KK = 100.0_DFP, GG = 60.0_DFP, &
                        lam = 60.0_DFP, nu = 0.25_DFP, tol = 1.0D-12

CALL e%SetQuietMode(math%yes)

! Test 1: the six pairs and nu itself
BLOCK
  CALL OK(ABS(GetPoissonRatio(lambda=lam, G=GG) - nu) .LT. tol, &
          "GetPoissonRatio: lambda, G")
  CALL OK(ABS(GetPoissonRatio(lambda=lam, mu=GG) - nu) .LT. tol, &
          "GetPoissonRatio: lambda, mu")
  CALL OK(ABS(GetPoissonRatio(lambda=lam, E=EE) - nu) .LT. tol, &
          "GetPoissonRatio: lambda, E")
  CALL OK(ABS(GetPoissonRatio(G=GG, E=EE) - nu) .LT. tol, &
          "GetPoissonRatio: G, E")
  CALL OK(ABS(GetPoissonRatio(lambda=lam, K=KK) - nu) .LT. tol, &
          "GetPoissonRatio: lambda, K")
  CALL OK(ABS(GetPoissonRatio(G=GG, K=KK) - nu) .LT. tol, &
          "GetPoissonRatio: G, K")
  CALL OK(ABS(GetPoissonRatio(E=EE, K=KK) - nu) .LT. tol, &
          "GetPoissonRatio: E, K")
  CALL OK(GetPoissonRatio(nu=0.3_DFP) .EQ. 0.3_DFP, &
          "GetPoissonRatio: nu itself")
END BLOCK
END PROGRAM main
