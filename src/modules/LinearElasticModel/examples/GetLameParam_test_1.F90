!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Lame parameters from any two elastic constants
!
! GetLameParam takes two of shearModulus, youngsModulus, poissonRatio
! and lambda. It returns the Lame parameters lam (lambda) and mu (G).
!
! The material is E = 2.5, nu = 0.25, lambda = mu = 1. Each of the six
! pairs must give lam = 1 and mu = 1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModelUtility, ONLY: GetLameParam
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: lam, mu

CALL e%SetQuietMode(math%yes)

! Test 1: E and nu
CALL Reset()
CALL GetLameParam(lam=lam, mu=mu, youngsModulus=2.5_DFP, &
                  poissonRatio=0.25_DFP)
CALL OK(IsLame(), "E and nu")

! Test 2: G and E
CALL Reset()
CALL GetLameParam(lam=lam, mu=mu, shearModulus=1.0_DFP, &
                  youngsModulus=2.5_DFP)
CALL OK(IsLame(), "G and E")

! Test 3: G and nu
CALL Reset()
CALL GetLameParam(lam=lam, mu=mu, shearModulus=1.0_DFP, &
                  poissonRatio=0.25_DFP)
CALL OK(IsLame(), "G and nu")

! Test 4: lambda and G
CALL Reset()
CALL GetLameParam(lam=lam, mu=mu, lambda=1.0_DFP, shearModulus=1.0_DFP)
CALL OK(IsLame(), "lambda and G")

! Test 5: lambda and E
CALL Reset()
CALL GetLameParam(lam=lam, mu=mu, lambda=1.0_DFP, youngsModulus=2.5_DFP)
CALL OK(IsLame(), "lambda and E")

! Test 6: lambda and nu
CALL Reset()
CALL GetLameParam(lam=lam, mu=mu, lambda=1.0_DFP, poissonRatio=0.25_DFP)
CALL OK(IsLame(), "lambda and nu")

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Reset
!----------------------------------------------------------------------------

! Set the outputs to values that are clearly wrong
SUBROUTINE Reset()
  lam = -1.0_DFP
  mu = -1.0_DFP
END SUBROUTINE Reset

!----------------------------------------------------------------------------
!                                                                     IsLame
!----------------------------------------------------------------------------

! True if lam = 1 and mu = 1
FUNCTION IsLame() RESULT(ans)
  LOGICAL :: ans
  ans = ABS(lam - 1.0_DFP) .LT. tol .AND. ABS(mu - 1.0_DFP) .LT. tol
END FUNCTION IsLame

END PROGRAM main
