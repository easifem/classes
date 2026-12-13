!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a 1D monomial with the function Monomial1D
!
! Monomial1D(degree, varname) returns the monomial varname^degree. It
! is elemental, so it also makes an array of monomials from an array
! of degrees.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the monomial y^4
BLOCK
  TYPE(Monomial1D_) :: obj

  obj = Monomial1D(degree=4_I4B, varname="y")
  CALL OK(obj%GetDegree() .EQ. 4_I4B, "degree is 4")
  CALL OK(obj%varname%chars() .EQ. "y", "varname is y")
  CALL OK(obj%uid .NE. 0_I4B, "uid is set")
END BLOCK

! Test 2: elemental call with three degrees
BLOCK
  TYPE(Monomial1D_) :: obj(3)
  INTEGER(I4B) :: ii

  obj = Monomial1D(degree=[0_I4B, 1_I4B, 2_I4B], varname="x")
  CALL OK(ALL([(obj(ii)%GetDegree(), ii=1, 3)] .EQ. [0, 1, 2]), &
          "degrees are 0, 1, 2")
END BLOCK

END PROGRAM main
