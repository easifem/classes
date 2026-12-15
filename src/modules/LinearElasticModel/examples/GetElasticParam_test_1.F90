!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elastic parameters of the default parameters
!
! The interface of `AbstractSolidMechanicsModel_`,
! which has no `props`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the constants, the tangent and the compliance in 3D
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: nu, G, lam, E, sp, C(6, 6), invC(6, 6), eye(6, 6)
  INTEGER(I4B) :: nrowC, ncolC, nrowInvC, ncolInvC, ii

  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  CALL obj%GetElasticParam(poissonRatio=nu, shearModulus=G, lambda=lam, &
                           youngsModulus=E, stiffnessPower=sp, C=C, &
                           invC=invC, nrowC=nrowC, ncolC=ncolC, &
                           nrowInvC=nrowInvC, ncolInvC=ncolInvC)

  eye = math%zero
  DO ii = 1, 6
    eye(ii, ii) = math%one
  END DO

  CALL OK(ABS(nu - 0.25_DFP) .LT. tol, "GetElasticParam: nu")
  CALL OK(ABS(G - 60.0_DFP) .LT. tol, "GetElasticParam: G")
  CALL OK(ABS(lam - 60.0_DFP) .LT. tol, "GetElasticParam: lambda")
  CALL OK(ABS(E - 150.0_DFP) .LT. tol, "GetElasticParam: E")
  CALL OK(ABS(sp) .LT. tol, "GetElasticParam: stiffnessPower")
  CALL OK(nrowC .EQ. 6 .AND. ncolC .EQ. 6 .AND. nrowInvC .EQ. 6 .AND. &
          ncolInvC .EQ. 6, "GetElasticParam: 6x6 in 3D")
  CALL OK(MAXVAL(ABS(MATMUL(C, invC) - eye)) .LT. tol, &
          "GetElasticParam: invC is the inverse of C")
END BLOCK
END PROGRAM main
