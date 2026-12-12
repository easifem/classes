!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the name of a user type
!
! The tests check that:
!
! - GetName returns the name given to SetName, without blanks,
! - GetName returns the name read by ParseLine1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserTypeData_Class, ONLY: UserTypeData_
IMPLICIT NONE

TYPE(UserTypeData_) :: obj
TYPE(String) :: aline, ans

CALL e%SetQuietMode(math%yes)

! Test 1: name given by SetName
BLOCK
  aline = "  Mesh_  "
  CALL obj%SetName(aline)
  ans = obj%GetName()
  CALL OK(ans%chars() .EQ. "Mesh_", "GetName: after SetName")
END BLOCK

! Test 2: name read from the header line
BLOCK
  aline = "TYPE, EXTENDS(Mesh_) :: FEMesh_"
  CALL obj%ParseLine1(aline)
  ans = obj%GetName()
  CALL OK(ans%chars() .EQ. "FEMesh_", "GetName: after ParseLine1")
END BLOCK

END PROGRAM main
