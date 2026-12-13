!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the order of a 3D polynomial
!
! GetOrder returns the largest total degree n1 + n2 + n3 over all
! terms. Terms with a zero coefficient count too.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial3D_Class, ONLY: Polynomial3D
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Polynomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: f = x^2 y + y z^3 + 1 has order 4
BLOCK
  INTEGER(I4B) :: degree(3, 3)
  degree(1, :) = [2, 1, 0]
  degree(2, :) = [0, 1, 3]
  degree(3, :) = [0, 0, 0]
  obj = Polynomial3D(coeff=[1.0_DFP, 1.0_DFP, 1.0_DFP], &
                     degree=degree, varname1="x", varname2="y", &
                     varname3="z")
  CALL OK(obj%GetOrder() .EQ. 4, "order of x^2 y + y z^3 + 1")
END BLOCK

! Test 2: a constant has order 0
BLOCK
  INTEGER(I4B) :: degree(1, 3)
  degree(1, :) = [0, 0, 0]
  obj = Polynomial3D(coeff=[5.0_DFP], degree=degree, varname1="x", &
                     varname2="y", varname3="z")
  CALL OK(obj%GetOrder() .EQ. 0, "order of a constant")
END BLOCK

! Test 3: an empty polynomial has order 0
BLOCK
  TYPE(Polynomial3D_) :: empty
  CALL OK(empty%GetOrder() .EQ. 0, "order of an empty polynomial")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
