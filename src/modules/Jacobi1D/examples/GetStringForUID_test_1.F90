!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetStringForUID method of Jacobi1D class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Jacobi1D_Class, ONLY: Jacobi1D_Pointer
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(Jacobi1D_), POINTER :: obj

CALL e%SetQuietMode(math%yes)

obj => Jacobi1D_Pointer(varname="x", n=3_I4B, alpha=0.0_DFP, &
                        beta=0.0_DFP)

! Test 1: the string is "P" // order // varname
BLOCK
  TYPE(String) :: astr
  astr = obj%GetStringForUID()
  CALL OK(astr%chars() .EQ. "P3x", "GetStringForUID: P3x")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
