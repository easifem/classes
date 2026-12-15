!> author: Shion Shimizu
! date: 2026-11-23
! summary: Size of the parameter data
!
! The size is the number of parameters, GetTotalProps.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the size is GetTotalProps
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL OK(obj%GetDataSize() .EQ. 2, "GetDataSize: two parameters")
END BLOCK
END PROGRAM main
