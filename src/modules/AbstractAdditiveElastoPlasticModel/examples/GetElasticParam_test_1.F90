!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic parameters of the default parameters
!
! K = 100 and G = 60 give E = 150 and nu = 0.25.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: E and nu
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP) :: EE, nu

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  CALL obj%GetElasticParam(youngsModulus=EE, poissonRatio=nu)
  CALL OK(ABS(EE - 150.0_DFP) .LT. tol .AND. ABS(nu - 0.25_DFP) .LT. tol, &
          "GetElasticParam: E and nu")
END BLOCK
END PROGRAM main
