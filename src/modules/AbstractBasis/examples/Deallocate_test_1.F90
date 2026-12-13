!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reset the AbstractBasis1D_ part of a 1D basis
!
! AbstractBasis1DDeallocate resets the parts that AbstractBasis1D_
! adds to AbstractFunction1D_: uid becomes 0 and varname becomes an
! empty string. Data of the child type stays.
!
! AbstractBasis1D_ is abstract, so the test uses the child Monomial1D_.

PROGRAM main
USE AbstractBasis_Class, ONLY: AbstractBasis1DDeallocate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial1D_) :: obj

CALL e%SetQuietMode(math%yes)

obj = Monomial1D(degree=3_I4B, varname="x")

! Test 1: the monomial x^3 has a uid and a variable name
CALL OK(obj%uid .NE. 0_I4B, "uid is set by Initiate")
CALL OK(obj%varname%chars() .EQ. "x", "varname is x")

! Test 2: uid and varname are reset
BLOCK
  CALL AbstractBasis1DDeallocate(obj)
  CALL OK(obj%uid .EQ. 0_I4B, "uid is 0")
  CALL OK(obj%varname%chars() .EQ. "", "varname is empty")
  CALL OK(obj%GetDegree() .EQ. 3_I4B, "degree of child is kept")
END BLOCK

END PROGRAM main
