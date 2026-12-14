!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a 1D monomial
!
! Deallocate resets the monomial: degree 0, uid 0 and an empty
! variable name. The generic Monomial1DDeallocate does the same.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Monomial1D_Class, ONLY: Monomial1DDeallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: type-bound Deallocate
BLOCK
  TYPE(Monomial1D_) :: obj

  obj = Monomial1D(degree=3_I4B, varname="x")
  CALL obj%DEALLOCATE()
  CALL OK(obj%GetDegree() .EQ. 0_I4B, "degree is 0")
  CALL OK(obj%uid .EQ. 0_I4B, "uid is 0")
  CALL OK(obj%varname%chars() .EQ. "", "varname is empty")
END BLOCK

! Test 2: the generic Monomial1DDeallocate
BLOCK
  TYPE(Monomial1D_) :: obj

  obj = Monomial1D(degree=2_I4B, varname="y")
  CALL Monomial1DDeallocate(obj)
  CALL OK(obj%GetDegree() .EQ. 0_I4B, "generic: degree is 0")
  CALL OK(obj%uid .EQ. 0_I4B, "generic: uid is 0")
END BLOCK

END PROGRAM main
