!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of values of a plastic input
!
! The default is one value per plastic input; a model can declare an own
! input with several values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE PlasticTestModel_Class, ONLY: VectorPlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: default and override
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(VectorPlasticTestModel_) :: vec

  CALL OK(obj%GetPlasticInputSize(1) .EQ. 1, "GetPlasticInputSize: default 1")
  CALL OK(obj%GetPlasticInputSize(2) .EQ. 0, &
          "GetPlasticInputSize: out of range")
  CALL OK(vec%GetPlasticInputSize(2) .EQ. 3, &
          "GetPlasticInputSize: vector input")
END BLOCK
END PROGRAM main
