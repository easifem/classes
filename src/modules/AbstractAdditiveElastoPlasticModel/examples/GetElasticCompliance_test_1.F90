!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic matrix of the elastic block
!
! The elastic model gives it from the elastic block.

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

! Test 1: same as the elastic model
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP) :: props(3), A(6, 6), B(6, 6)

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  props = [100.0_DFP, 60.0_DFP, math%two]
  CALL obj%GetElasticCompliance(props=props, invCe=A)
  CALL linear%GetElasticCompliance(props=props(1:2), invCe=B)
  CALL OK(MAXVAL(ABS(A - B)) .LT. tol, "GetElasticCompliance: elastic model")
END BLOCK
END PROGRAM main
