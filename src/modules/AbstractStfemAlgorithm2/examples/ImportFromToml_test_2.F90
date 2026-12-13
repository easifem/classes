!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: ImportFromToml reads a named table from a toml file

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(AbstractStfemAlgorithm2_) :: obj
CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_1.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: read the [algoK] table by name
BLOCK
  CALL obj%ImportFromToml(tomlName="algoK", filename=filename)
  CALL OK(obj%scalingOpt .EQ. "K", "[algoK] gives scalingOpt K")
END BLOCK

! Test 2: read another table into the same object
BLOCK
  CALL obj%ImportFromToml(tomlName="algoMass", filename=filename)
  CALL OK(obj%scalingOpt .EQ. "M", "[algoMass] gives scalingOpt M")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
