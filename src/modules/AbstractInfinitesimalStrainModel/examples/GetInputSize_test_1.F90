!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of values of an input
!
! The default is one value per input and zero out of range; a model can
! declare an input with several values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ElasticTestModel_Class, ONLY: VectorTestModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: default
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL OK(obj%GetInputSize(1) .EQ. 1 .AND. obj%GetInputSize(2) .EQ. 1, &
          "GetInputSize: default 1")
  CALL OK(obj%GetInputSize(3) .EQ. 0, "GetInputSize: out of range")
END BLOCK

! Test 2: an input of three values
BLOCK
  TYPE(VectorTestModel_) :: obj

  CALL OK(obj%GetInputSize(2) .EQ. 1, "GetInputSize: scalar input")
  CALL OK(obj%GetInputSize(3) .EQ. 3, "GetInputSize: vector input")
END BLOCK
END PROGRAM main
