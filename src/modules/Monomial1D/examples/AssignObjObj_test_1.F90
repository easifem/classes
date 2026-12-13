!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Assign one 1D monomial to another
!
! The assignment obj = obj2 copies the degree, the variable name and
! the uid.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: copy of z^3 into an object that holds x^1
BLOCK
  TYPE(Monomial1D_) :: obj, obj2

  CALL obj%Initiate(degree=1_I4B, varname="x")
  CALL obj2%Initiate(degree=3_I4B, varname="z")
  obj = obj2
  CALL OK(obj%GetDegree() .EQ. 3_I4B, "degree is 3")
  CALL OK(obj%varname%chars() .EQ. "z", "varname is z")
  CALL OK(obj%uid .EQ. obj2%uid, "uid is copied")
END BLOCK

! Test 2: the copy does not change when the source changes
BLOCK
  TYPE(Monomial1D_) :: obj, obj2

  obj2 = Monomial1D(degree=2_I4B, varname="x")
  obj = obj2
  CALL obj2%Initiate(degree=6_I4B, varname="y")
  CALL OK(obj%GetDegree() .EQ. 2_I4B, "copy keeps degree 2")
  CALL OK(obj%varname%chars() .EQ. "x", "copy keeps varname x")
END BLOCK

END PROGRAM main
