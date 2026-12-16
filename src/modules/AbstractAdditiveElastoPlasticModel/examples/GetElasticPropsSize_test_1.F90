!> author: Shion Shimizu
! date: 2026-11-25
! summary: Size of the elastic block of props
!
! Zero without an elastic model, two with a linear elastic model.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: before and after SetElasticModel
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)

  CALL OK(obj%GetElasticPropsSize() .EQ. 0, "GetElasticPropsSize: none")
  CALL obj%SetElasticModel(linear)
  CALL OK(obj%GetElasticPropsSize() .EQ. 2, "GetElasticPropsSize: linear")
END BLOCK
END PROGRAM main
