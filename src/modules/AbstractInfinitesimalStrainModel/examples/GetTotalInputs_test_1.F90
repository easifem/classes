!> author: Shion Shimizu
! date: 2026-11-24
! summary: Number of inputs of the model
!
! The default is one input for each parameter.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: two parameters, two inputs
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL OK(obj%GetTotalInputs() .EQ. 2, "GetTotalInputs: two inputs")
END BLOCK

! Test 2: a third parameter adds one input
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL obj%ImportFromToml(tomlName="extra", filename="./toml/model.toml")
  CALL OK(obj%GetTotalInputs() .EQ. 3, "GetTotalInputs: one more input")
END BLOCK
END PROGRAM main
