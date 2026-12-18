!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: ImportFromToml reads a named table from a toml file
!
! scalingOpt is optional: a table without it gives the default "M" of
! the type and no error. An empty value gives a blank.

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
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

! Test 3: a table without scalingOpt gives the default M, with no error
BLOCK
  INTEGER(I4B) :: nerr

  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%ImportFromToml(tomlName="algoDefault", filename=filename)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL e%SetStopOnError(math%yes)
  CALL OK(nerr .EQ. 0, "[algoDefault] raises no error")
  CALL OK(obj%scalingOpt .EQ. "M", "[algoDefault] gives scalingOpt M")
END BLOCK

! Test 4: an empty scalingOpt gives a blank
BLOCK
  CALL obj%ImportFromToml(tomlName="algoEmpty", filename=filename)
  CALL OK(obj%scalingOpt .EQ. " ", "[algoEmpty] gives a blank")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
