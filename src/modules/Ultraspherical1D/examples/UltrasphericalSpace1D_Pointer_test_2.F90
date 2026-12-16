!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Check of lambda in the constructor UltrasphericalSpace1D_Pointer
!
! The parameter lambda must be greater than -0.5. A debug build raises
! an error for other values, and a warning for lambda = 0.
! SetStopOnError(.FALSE.) lets the program go on, so the test can count
! the errors and the warnings.
!
! The checks of the errors need a debug build of easifemClasses.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_Pointer
IMPLICIT NONE

CLASS(UltrasphericalSpace1D_), POINTER :: ptr
INTEGER(I4B) :: nerr, nwarn

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: a valid value between -0.5 and 0
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  nwarn = e%GetCounter(EXCEPTION_WARNING)
  ptr => UltrasphericalSpace1D_Pointer(lambda=-0.25_DFP)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "valid, no error")
  CALL OK(e%GetCounter(EXCEPTION_WARNING) .EQ. nwarn, "valid, no warning")
  DEALLOCATE (ptr)
END BLOCK

! Test 2: the limit -0.5 is invalid
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  ptr => UltrasphericalSpace1D_Pointer(lambda=-0.5_DFP)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "lambda = -0.5, one error")
  DEALLOCATE (ptr)
END BLOCK

! Test 3: lambda = 0 gives a warning and no error
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  nwarn = e%GetCounter(EXCEPTION_WARNING)
  ptr => UltrasphericalSpace1D_Pointer(lambda=0.0_DFP)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "lambda = 0, no error")
  CALL OK(e%GetCounter(EXCEPTION_WARNING) .EQ. nwarn + 1, &
          "lambda = 0, one warning")
  DEALLOCATE (ptr)
END BLOCK

CALL e%SetStopOnError(math%yes)

END PROGRAM main
