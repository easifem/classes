!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: All four isotropic constants from any two of them
!
! The free routine GetElasticParam of LinearElasticModelUtility takes
! two of shearModulus, youngsModulus, poissonRatio and lambda. It
! returns all four in lam, G, EE and nu.
!
! The material is E = 2.5, nu = 0.25, lambda = G = 1. Each of the six
! pairs must give back all four values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModelUtility, ONLY: GetElasticParam
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: lam, G, EE, nu

CALL e%SetQuietMode(math%yes)

! Test 1: E and nu
CALL Reset()
CALL GetElasticParam(lam=lam, G=G, EE=EE, nu=nu, &
                     youngsModulus=2.5_DFP, poissonRatio=0.25_DFP)
CALL OK(IsMaterial(), "E and nu")

! Test 2: G and E
CALL Reset()
CALL GetElasticParam(lam=lam, G=G, EE=EE, nu=nu, &
                     shearModulus=1.0_DFP, youngsModulus=2.5_DFP)
CALL OK(IsMaterial(), "G and E")

! Test 3: G and nu
CALL Reset()
CALL GetElasticParam(lam=lam, G=G, EE=EE, nu=nu, &
                     shearModulus=1.0_DFP, poissonRatio=0.25_DFP)
CALL OK(IsMaterial(), "G and nu")

! Test 4: lambda and G
CALL Reset()
CALL GetElasticParam(lam=lam, G=G, EE=EE, nu=nu, &
                     lambda=1.0_DFP, shearModulus=1.0_DFP)
CALL OK(IsMaterial(), "lambda and G")

! Test 5: lambda and E
CALL Reset()
CALL GetElasticParam(lam=lam, G=G, EE=EE, nu=nu, &
                     lambda=1.0_DFP, youngsModulus=2.5_DFP)
CALL OK(IsMaterial(), "lambda and E")

! Test 6: lambda and nu
CALL Reset()
CALL GetElasticParam(lam=lam, G=G, EE=EE, nu=nu, &
                     lambda=1.0_DFP, poissonRatio=0.25_DFP)
CALL OK(IsMaterial(), "lambda and nu")

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Reset
!----------------------------------------------------------------------------

! Set the outputs to values that are clearly wrong
SUBROUTINE Reset()
  lam = -1.0_DFP
  G = -1.0_DFP
  EE = -1.0_DFP
  nu = -1.0_DFP
END SUBROUTINE Reset

!----------------------------------------------------------------------------
!                                                                 IsMaterial
!----------------------------------------------------------------------------

! True if lam, G, EE and nu are the constants of the test material
FUNCTION IsMaterial() RESULT(ans)
  LOGICAL :: ans
  ans = ABS(lam - 1.0_DFP) .LT. tol .AND. ABS(G - 1.0_DFP) .LT. tol &
        .AND. ABS(EE - 2.5_DFP) .LT. tol .AND. ABS(nu - 0.25_DFP) .LT. tol
END FUNCTION IsMaterial

END PROGRAM main
