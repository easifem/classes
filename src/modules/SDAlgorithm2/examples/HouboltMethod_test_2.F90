!> author: Shion Shimizu
! date: 2026-12-18
! summary: Wrong parameter of the single step Houbolt method
!
! gamma1 must be greater than -1/2. It is user input, so a wrong value
! raises one error in every build. A valid value raises no error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(SDAlgorithm2_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: gamma1 = -0.5 is not greater than -1/2
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%HouboltMethod(gamma1=-0.5_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. 1, "gamma1 = -0.5: one error")

! Test 2: gamma1 = 0 is valid
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%HouboltMethod(gamma1=0.0_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. 0, "gamma1 = 0: no error")

CALL obj%DEALLOCATE()
CALL e%SetStopOnError(math%yes)

END PROGRAM main
