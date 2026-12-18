!> author: Shion Shimizu
! date: 2026-12-18
! summary: ImportFromToml with values shorter than the part that is read
!
! Reads ImportFromToml_test_3.toml. The method name is compared by its
! first four letters, form and forceEvaluation by their first letter.
! Shorter values, also empty ones, must not be read past their end. They
! are padded with blanks, so they are unknown values: each raises one
! error in a debug build and none in a release build. The library is
! built with bounds checks in Debug, so a read past the end stops this
! program.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CSDAlgorithm2_Class, ONLY: CSDAlgorithm2_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: errorsPerValue = 1
#else
INTEGER(I4B), PARAMETER :: errorsPerValue = 0
#endif

CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_3.toml"
TYPE(CSDAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: methodName = "TR" is an unknown method
CALL OK(CountErrors("shortName") .EQ. errorsPerValue, &
        "methodName TR: unknown method")

! Test 2: methodName = "" is an unknown method
CALL OK(CountErrors("emptyName") .EQ. errorsPerValue, &
        "empty methodName: unknown method")

! Test 3: form = "" and forceEvaluation = "" are unknown options
CALL OK(CountErrors("emptyOptions") .EQ. 2 * errorsPerValue, &
        "empty form and forceEvaluation: unknown options")

CALL e%SetStopOnError(math%yes)
CALL obj%DEALLOCATE()

CONTAINS

! Imports the table tomlName and returns the number of new errors
FUNCTION CountErrors(tomlName) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: tomlName
  INTEGER(I4B) :: ans

  ans = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%ImportFromToml(tomlName=tomlName, filename=filename)
  ans = e%GetCounter(EXCEPTION_ERROR) - ans
END FUNCTION CountErrors

END PROGRAM main
