!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reset the AbstractBasis3D_ part of a 3D basis
!
! AbstractBasis3DDeallocate sets uid to 0 and the three variable names
! to empty strings.
!
! AbstractBasis3D_ is abstract, so the test uses the child Monomial3D_.

PROGRAM main
USE AbstractBasis_Class, ONLY: AbstractBasis3DDeallocate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

obj = Monomial3D(n1=1_I4B, n2=2_I4B, n3=3_I4B, varname1="x", &
                 varname2="y", varname3="z")

! Test 1: the monomial x y^2 z^3 has a uid and variable names
CALL OK(obj%uid .NE. 0_I4B, "uid is set by Initiate")
CALL OK(obj%varname(3)%chars() .EQ. "z", "third varname is z")

! Test 2: uid and the three varnames are reset
BLOCK
  CALL AbstractBasis3DDeallocate(obj)
  CALL OK(obj%uid .EQ. 0_I4B, "uid is 0")
  CALL OK(obj%varname(1)%chars() .EQ. "", "varname 1 is empty")
  CALL OK(obj%varname(2)%chars() .EQ. "", "varname 2 is empty")
  CALL OK(obj%varname(3)%chars() .EQ. "", "varname 3 is empty")
END BLOCK

END PROGRAM main
