!> author: Shion Shimizu
! date: 2026-11-25
! summary: Set the elastic model
!
! The defaults of the elastic model become the elastic block.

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

! Test 1: K and G of the elastic model
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  props = obj%GetDefaultProps()
  CALL OK(SIZE(props) .EQ. 3, "SetElasticModel: three parameters")
  CALL OK(ABS(props(1) - 100.0_DFP) .LT. tol .AND. &
          ABS(props(2) - 60.0_DFP) .LT. tol, "SetElasticModel: K and G")
END BLOCK
END PROGRAM main
