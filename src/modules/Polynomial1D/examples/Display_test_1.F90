!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Print a 1D polynomial
!
! Display prints msg followed by the string of GetDisplayString.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Polynomial1D_) :: p

CALL e%SetQuietMode(math%yes)

p = Polynomial1D(coeff=[1.0_DFP, -2.0_DFP, 3.0_DFP], &
                 degree=[0_I4B, 1_I4B, 2_I4B], varname="x")

! Test 1: print to the default unit
BLOCK
  CALL p%Display(msg="p = ")
  CALL OK(.TRUE., "Display without unitno")
END BLOCK

! Test 2: print to stdout
BLOCK
  CALL p%Display(msg="p = ", unitno=stdout)
  CALL OK(.TRUE., "Display with unitno")
END BLOCK

CALL p%DEALLOCATE()
END PROGRAM main
