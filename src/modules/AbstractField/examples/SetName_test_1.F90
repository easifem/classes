!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Set the name of a field
!
! SetName replaces the name; trailing blanks are removed. GetName
! returns the name. ScalarField_ is the concrete field.

PROGRAM main
USE AbstractField_Class, ONLY: AbstractFieldDeallocate
USE AbstractField_Class, ONLY: AbstractFieldInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ScalarField_) :: x

CALL e%SetQuietMode(math%yes)

CALL AbstractFieldInitiate(obj=x, name="u", engine="NATIVE_SERIAL")

! Test 1: new name
BLOCK
  CALL x%SetName("pressure")
  CALL OK(x%GetName() .EQ. "pressure", "SetName: new name")
END BLOCK

! Test 2: trailing blanks are removed
BLOCK
  CALL x%SetName("temp   ")
  CALL OK(LEN(x%GetName()) .EQ. 4, "SetName: trailing blanks")
END BLOCK

! Test 3: SetName keeps the other data
BLOCK
  CALL OK(x%GetEngineName() .EQ. "NATIVE_SERIAL", "SetName: engine kept")
  CALL OK(x%IsInitiated(), "SetName: still initiated")
END BLOCK

CALL AbstractFieldDeallocate(x)
END PROGRAM main
