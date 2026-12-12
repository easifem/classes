!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Parse the last line of a user type
!
! ParseLine1 reads the header line, then ParseLine2 reads the
! `END TYPE` line.
!
! The tests check that:
!
! - ParseLine2 raises no error for a valid `END TYPE` line,
! - ParseLine2 keeps the name read by ParseLine1,
! - a line with leading blanks is also accepted.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserTypeData_Class, ONLY: UserTypeData_
IMPLICIT NONE

TYPE(UserTypeData_) :: obj
TYPE(String) :: aline, ans
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)

aline = "TYPE :: Mesh_"
CALL obj%ParseLine1(aline)

! Test 1: valid END TYPE line
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  aline = "END TYPE Mesh_"
  CALL obj%ParseLine2(aline)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "ParseLine2: no error")
END BLOCK

! Test 2: the name does not change
BLOCK
  ans = obj%GetName()
  CALL OK(ans%chars() .EQ. "Mesh_", "ParseLine2: name kept")
END BLOCK

! Test 3: END TYPE line with leading blanks
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  aline = "    END TYPE Mesh_  "
  CALL obj%ParseLine2(aline)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          "ParseLine2: leading blanks")
END BLOCK

END PROGRAM main
