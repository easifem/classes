!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if a given input is used
!
! With E, nu, K and sy given, K is not used.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: a third elastic constant
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  LOGICAL(LGT) :: isGiven(6)

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  isGiven = [.TRUE., .TRUE., .TRUE., .FALSE., .FALSE., .TRUE.]
  CALL OK(obj%IsInputUsed(1, isGiven), "IsInputUsed: E")
  CALL OK(.NOT. obj%IsInputUsed(3, isGiven), "IsInputUsed: third constant")
  CALL OK(obj%IsInputUsed(6, isGiven), "IsInputUsed: yieldStress")
END BLOCK
END PROGRAM main
