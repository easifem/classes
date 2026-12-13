!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate resets a 2D monomial
!
! After Deallocate both powers are -1, the uid is 0 and the variable
! names are empty.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Monomial2D_Class, ONLY: Monomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial2D_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(n1=2, n2=3, varname1="x", varname2="y")
CALL obj%DEALLOCATE()

! Test 1: powers are -1 and uid is 0
BLOCK
  CALL OK(ALL(obj%GetDegree() .EQ. [-1, -1]), "degree is -1")
  CALL OK(obj%uid .EQ. 0, "uid is 0")
END BLOCK

! Test 2: variable names are empty
BLOCK
  TYPE(String) :: varname(2)
  varname = obj%GetVarname()
  CALL OK(LEN_TRIM(varname(1)%chars()) .EQ. 0, "varname 1 is empty")
  CALL OK(LEN_TRIM(varname(2)%chars()) .EQ. 0, "varname 2 is empty")
END BLOCK

END PROGRAM main
