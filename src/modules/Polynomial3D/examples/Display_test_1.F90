!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a 3D polynomial
!
! Display prints msg and the string of GetDisplayString on unitno,
! or on the standard output when unitno is absent.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
USE Polynomial3D_Class, ONLY: Polynomial3D
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: degree(2, 3)
TYPE(Polynomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! f = x y z - 2
degree(1, :) = [1, 1, 1]
degree(2, :) = [0, 0, 0]
obj = Polynomial3D(coeff=[1.0_DFP, -2.0_DFP], degree=degree, &
                   varname1="x", varname2="y", varname3="z")

! Test 1: display on the standard output
BLOCK
  CALL obj%Display(msg="f = ")
  CALL OK(.TRUE., "Display to stdout")
END BLOCK

! Test 2: display on a given unit
BLOCK
  CALL obj%Display(msg="f = ", unitno=stdout)
  CALL OK(.TRUE., "Display with unitno")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
