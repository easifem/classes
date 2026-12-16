!> author: Shion Shimizu
! date: 2026-11-25
! summary: Name of a parameter
!
! The names of the elastic model first.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: K, G, then yieldStress
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  CALL OK(obj%GetPropName(1) .EQ. "bulkModulus" .AND. &
          obj%GetPropName(2) .EQ. "shearModulus" .AND. &
          obj%GetPropName(3) .EQ. "yieldStress", "GetPropName: names")
  CALL OK(obj%GetPropName(0) .EQ. "", "GetPropName: out of range")
END BLOCK
END PROGRAM main
