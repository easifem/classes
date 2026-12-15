!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if a given input is used
!
! The default uses every given input.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: K given, G not given
BLOCK
  TYPE(ElasticTestModel_) :: obj
  LOGICAL(LGT) :: isGiven(2)

  isGiven = [.TRUE., .FALSE.]
  CALL OK(obj%IsInputUsed(1, isGiven), "IsInputUsed: given input")
  CALL OK(.NOT. obj%IsInputUsed(2, isGiven), "IsInputUsed: not given")
  CALL OK(.NOT. obj%IsInputUsed(3, isGiven), "IsInputUsed: out of range")
END BLOCK
END PROGRAM main
