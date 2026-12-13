!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the name of a user type
!
! The tests check that:
!
! - SetName removes the blanks before and after the name,
! - a second call replaces the name.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserTypeData_Class, ONLY: UserTypeData_
IMPLICIT NONE

TYPE(UserTypeData_) :: obj
TYPE(String) :: val, ans

CALL e%SetQuietMode(math%yes)

! Test 1: blanks are removed
BLOCK
  val = "   ScalarField_   "
  CALL obj%SetName(val)
  ans = obj%GetName()
  CALL OK(ans%chars() .EQ. "ScalarField_", "SetName: blanks removed")
END BLOCK

! Test 2: a second call replaces the name
BLOCK
  val = "VectorField_"
  CALL obj%SetName(val)
  ans = obj%GetName()
  CALL OK(ans%chars() .EQ. "VectorField_", "SetName: name replaced")
END BLOCK

END PROGRAM main
