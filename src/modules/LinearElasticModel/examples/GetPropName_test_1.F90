!> author: Shion Shimizu
! date: 2026-11-23
! summary: Names of the elastic block
!
! `bulkModulus` and `shearModulus`, and an empty string otherwise.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the two names
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL OK(obj%GetPropName(1) .EQ. "bulkModulus" .AND. &
          obj%GetPropName(2) .EQ. "shearModulus", &
          "GetPropName: two names")
  CALL OK(LEN(obj%GetPropName(3)) .EQ. 0, &
          "GetPropName: empty otherwise")
END BLOCK
END PROGRAM main
