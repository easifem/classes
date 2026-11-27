!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of values of an input
!
! The elastic model answers for its inputs, `GetPlasticInputSize` for the
! others.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: VectorPlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: five elastic inputs, then yieldStress and a vector
BLOCK
  TYPE(VectorPlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL obj%SetElasticModel(linear)
  CALL OK(obj%GetInputSize(1) .EQ. 1 .AND. obj%GetInputSize(5) .EQ. 1, &
          "GetInputSize: elastic inputs")
  CALL OK(obj%GetInputSize(6) .EQ. 1 .AND. obj%GetInputSize(7) .EQ. 3, &
          "GetInputSize: plastic inputs")
  CALL OK(obj%GetInputSize(8) .EQ. 0, "GetInputSize: out of range")
  CALL OK(obj%GetTotalInputValues() .EQ. 9, "GetInputSize: total 9")
END BLOCK
END PROGRAM main
