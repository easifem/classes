!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reset the AbstractBasis2D_ part of a 2D basis
!
! AbstractBasis2DDeallocate sets uid to 0 and both variable names to
! empty strings.
!
! AbstractBasis2D_ is abstract, so the test uses the child Monomial2D_.

PROGRAM main
USE AbstractBasis_Class, ONLY: AbstractBasis2DDeallocate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial2D_Class, ONLY: Monomial2D
USE Monomial2D_Class, ONLY: Monomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial2D_) :: obj

CALL e%SetQuietMode(math%yes)

obj = Monomial2D(n1=1_I4B, n2=2_I4B, varname1="x", varname2="y")

! Test 1: the monomial x y^2 has a uid and variable names
CALL OK(obj%uid .NE. 0_I4B, "uid is set by Initiate")
CALL OK(obj%varname(2)%chars() .EQ. "y", "second varname is y")

! Test 2: uid and both varnames are reset
BLOCK
  CALL AbstractBasis2DDeallocate(obj)
  CALL OK(obj%uid .EQ. 0_I4B, "uid is 0")
  CALL OK(obj%varname(1)%chars() .EQ. "", "varname 1 is empty")
  CALL OK(obj%varname(2)%chars() .EQ. "", "varname 2 is empty")
END BLOCK

END PROGRAM main
