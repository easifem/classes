!> author: Shion Shimizu
! date: 2026-11-23
! summary: Names of the inputs
!
! The five names, and an empty string otherwise.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the five keys
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL OK(obj%GetInputName(1) .EQ. "youngsModulus" .AND. &
          obj%GetInputName(2) .EQ. "poissonRatio" .AND. &
          obj%GetInputName(3) .EQ. "bulkModulus" .AND. &
          obj%GetInputName(4) .EQ. "shearModulus" .AND. &
          obj%GetInputName(5) .EQ. "lambda", &
          "GetInputName: five keys")
  CALL OK(LEN(obj%GetInputName(6)) .EQ. 0, &
          "GetInputName: empty otherwise")
END BLOCK
END PROGRAM main
