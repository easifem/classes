!> author: Shion Shimizu
! date: 2026-12-18
! summary: ImportFromToml of TDGAlgorithm2_ with an unknown or empty
!   methodName
!
! Only the first letter of methodName counts. "Euler" is unknown: a debug
! build raises one error, and alpha is 1. An empty methodName is padded
! with a blank, so it is unknown too; nothing is read outside the string.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE TDGAlgorithm2_Class, ONLY: TDGAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_3.toml"
TYPE(TDGAlgorithm2_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: unknown methodName
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%ImportFromToml(tomlName="unknown", filename=filename)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "unknown: one error in debug")
  CALL OK(ABS(obj%alpha - 1.0_DFP) .LT. tol, "unknown: alpha = 1")
END BLOCK

! Test 2: empty methodName
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%ImportFromToml(tomlName="empty", filename=filename)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "empty: one error in debug")
  CALL OK(ABS(obj%alpha - 1.0_DFP) .LT. tol, "empty: alpha = 1")
END BLOCK

CALL obj%DEALLOCATE()
CALL e%SetStopOnError(math%yes)

END PROGRAM main
