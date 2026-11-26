!> author: Shion Shimizu
! date: 2026-11-25
! summary: Check the model before use
!
! The default accepts the model.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: accepted, with an empty message
BLOCK
  TYPE(ElasticTestModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(isok .AND. LEN(msg) .EQ. 0, "ValidateModel: accepted")
END BLOCK
END PROGRAM main
