!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Check whether a field is constant
!
! IsConstant is true only when fieldType is TypeField%constant. The
! fields that are constant in space only or in time only are not
! constant. ScalarField_ is the concrete field.

PROGRAM main
USE AbstractField_Class, ONLY: AbstractFieldDeallocate
USE AbstractField_Class, ONLY: AbstractFieldInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldOpt_Class, ONLY: TypeField => TypeFieldOpt
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ScalarField_) :: x

CALL e%SetQuietMode(math%yes)

! Test 1: normal field
BLOCK
  CALL AbstractFieldInitiate(obj=x, name="u", engine="NATIVE_SERIAL")
  CALL OK(.NOT. x%IsConstant(), "IsConstant: normal")
  CALL AbstractFieldDeallocate(x)
END BLOCK

! Test 2: constant field
BLOCK
  CALL AbstractFieldInitiate(obj=x, name="u", engine="NATIVE_SERIAL", &
                             fieldType=TypeField%constant)
  CALL OK(x%IsConstant(), "IsConstant: constant")
  CALL AbstractFieldDeallocate(x)
END BLOCK

! Test 3: constant in space only
BLOCK
  CALL AbstractFieldInitiate(obj=x, name="u", engine="NATIVE_SERIAL", &
                             fieldType=TypeField%constantSpace)
  CALL OK(.NOT. x%IsConstant(), "IsConstant: constantSpace")
  CALL AbstractFieldDeallocate(x)
END BLOCK

! Test 4: constant in time only
BLOCK
  CALL AbstractFieldInitiate(obj=x, name="u", engine="NATIVE_SERIAL", &
                             fieldType=TypeField%constantTime)
  CALL OK(.NOT. x%IsConstant(), "IsConstant: constantTime")
  CALL AbstractFieldDeallocate(x)
END BLOCK
END PROGRAM main
