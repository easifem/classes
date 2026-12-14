!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a 3D monomial
!
! Deallocate (and the module routine Monomial3DDeallocate) resets the
! powers to -1, the uid to 0 and the variable names to empty strings.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Monomial3D_Class, ONLY: Monomial3DDeallocate
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: a new object has powers -1
BLOCK
  TYPE(Monomial3D_) :: obj
  CALL OK(ALL(obj%GetDegree() .EQ. [-1, -1, -1]), "default degree")
END BLOCK

! Test 2: the method Deallocate resets the object
BLOCK
  TYPE(Monomial3D_) :: obj
  TYPE(String) :: varname(3)
  obj = Monomial3D(n1=1, n2=2, n3=3, varname1="x", varname2="y", &
                   varname3="z")
  CALL obj%Deallocate()
  varname = obj%GetVarname()
  CALL OK(ALL(obj%GetDegree() .EQ. [-1, -1, -1]), "method: degree")
  CALL OK(obj%uid .EQ. 0, "method: uid")
  CALL OK(LEN(varname(1)%Chars()) .EQ. 0, "method: varname 1 empty")
END BLOCK

! Test 3: the module routine Monomial3DDeallocate does the same
BLOCK
  TYPE(Monomial3D_) :: obj
  obj = Monomial3D(n1=1, n2=2, n3=3, varname1="x", varname2="y", &
                   varname3="z")
  CALL Monomial3DDeallocate(obj)
  CALL OK(ALL(obj%GetDegree() .EQ. [-1, -1, -1]), "routine: degree")
  CALL OK(obj%uid .EQ. 0, "routine: uid")
END BLOCK

END PROGRAM main
