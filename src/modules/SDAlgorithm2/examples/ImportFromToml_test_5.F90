!> author: Shion Shimizu
! date: 2026-12-17
! summary: Short and empty option strings of SDAlgorithm2_
!
! The algorithm reads only the first letters of these strings. A string
! that is too short is padded with blanks, so it is an unknown option. It
! reads nothing outside the string. An empty form or force evaluation
! option and an unknown methodName raise one error in every build. A
! wrong form or force evaluation option is not stored.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! an unknown option is an error in every build
INTEGER(I4B), PARAMETER :: expectedErrors = 1
INTEGER(I4B), PARAMETER :: nameErrors = 1

CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_5.toml"
TYPE(SDAlgorithm2_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: empty form
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%SetForm("")
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "empty form: one error")
  CALL OK(obj%GetForm() .EQ. "U", "empty form: form U kept")
END BLOCK

! Test 2: empty force evaluation option
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%SetForceEvaluation("")
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "empty forceEvaluation: one error")
  CALL OK(obj%GetForceEvaluation() .EQ. "I", &
          "empty forceEvaluation: option I kept")
END BLOCK

! Test 3: methodName with one letter
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%ImportFromToml(tomlName="oneLetter", &
                          filename=filename)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. nameErrors, "one letter: one error")
END BLOCK

! Test 4: empty methodName
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%ImportFromToml(tomlName="empty", &
                          filename=filename)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. nameErrors, "empty methodName: one error")
END BLOCK

CALL obj%DEALLOCATE()
CALL e%SetStopOnError(math%yes)

END PROGRAM main
