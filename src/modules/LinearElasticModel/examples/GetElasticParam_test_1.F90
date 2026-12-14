!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the elastic parameters of a linear elastic model
!
! GetElasticParam is the type-bound method of LinearElasticModel_.
! Every output is optional. The model is isotropic and plane strain,
! with E = 2.5, nu = 0.25 and stiffnessPower = 2, so G = 1, lambda = 1
! and the matrices are 3 by 3.
!
! The tests check that:
!
! - the scalar parameters are returned,
! - nrowC, ncolC, nrowInvC and ncolInvC are 3,
! - C and invC are returned, and C times invC is the identity.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(LinearElasticModel_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                  isPlaneStrain=math%yes, youngsModulus=2.5_DFP, &
                  poissonRatio=0.25_DFP, stiffnessPower=2.0_DFP)

! Test 1: scalar parameters
BLOCK
  REAL(DFP) :: poissonRatio, shearModulus, lambda, youngsModulus, &
               stiffnessPower
  CALL obj%GetElasticParam(poissonRatio=poissonRatio, &
                           shearModulus=shearModulus, lambda=lambda, &
                           youngsModulus=youngsModulus, &
                           stiffnessPower=stiffnessPower)
  CALL OK(ABS(poissonRatio - 0.25_DFP) .LT. tol, "poissonRatio")
  CALL OK(ABS(shearModulus - 1.0_DFP) .LT. tol, "shearModulus")
  CALL OK(ABS(lambda - 1.0_DFP) .LT. tol, "lambda")
  CALL OK(ABS(youngsModulus - 2.5_DFP) .LT. tol, "youngsModulus")
  CALL OK(ABS(stiffnessPower - 2.0_DFP) .LT. tol, "stiffnessPower")
END BLOCK

! Test 2: matrices and their sizes
BLOCK
  REAL(DFP) :: C(3, 3), invC(3, 3), eye3(3, 3)
  INTEGER(I4B) :: nrowC, ncolC, nrowInvC, ncolInvC, ii

  CALL obj%GetElasticParam(C=C, invC=invC, nrowC=nrowC, ncolC=ncolC, &
                           nrowInvC=nrowInvC, ncolInvC=ncolInvC)
  CALL OK(nrowC .EQ. 3 .AND. ncolC .EQ. 3 .AND. nrowInvC .EQ. 3 .AND. &
          ncolInvC .EQ. 3, "sizes are 3")
  CALL OK(ABS(C(1, 1) - 3.0_DFP) .LT. tol, "C(1,1)")

  eye3 = 0.0_DFP
  DO ii = 1, 3
    eye3(ii, ii) = 1.0_DFP
  END DO
  CALL OK(ALL(ABS(MATMUL(C, invC) - eye3) .LT. tol), "C * invC = I")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
