!> author: Shion Shimizu
! date: 2026-11-24
! summary: True if the material must give an input
!
! The default is false for every input.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: no input is required by default
BLOCK
  TYPE(ElasticTestModel_) :: obj
  INTEGER :: ii
  LOGICAL :: isAny

  isAny = .FALSE.
  DO ii = 1, obj%GetTotalInputs()
    isAny = isAny .OR. obj%IsInputRequired(ii)
  END DO

  CALL OK(.NOT. isAny, "IsInputRequired: false by default")
END BLOCK
END PROGRAM main
