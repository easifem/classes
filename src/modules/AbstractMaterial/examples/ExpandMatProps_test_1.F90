!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Grow the storage of material properties
!
! AbstractMaterial_ is abstract. The test uses an empty child type.
! ExpandMatProps allocates 20 slots on the first call. Later calls
! make the storage larger and keep the stored UserFunction_ targets.
! AddMaterial calls it when the storage is full.
!
! The tests check that:
!
! - a call on an object without properties is followed by working
!   AddMaterial calls,
! - targets added before a call are the same after it.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

TYPE(TestMaterial_) :: obj

CALL e%SetQuietMode(math%yes)
CALL AbstractMaterialInitiate(obj, name="steel")

! Test 1: first call on an empty object
BLOCK
  CALL obj%ExpandMatProps()
  CALL obj%AddMaterial(name="density")
  CALL OK(obj%IsMaterialPresent("density"), &
          "ExpandMatProps: AddMaterial after first call")
END BLOCK

! Test 2: targets are kept by a later call
BLOCK
  TYPE(UserFunction_), POINTER :: before, after
  before => obj%GetMaterialPointer("density")
  CALL before%SetName("rho")
  CALL obj%ExpandMatProps()
  after => obj%GetMaterialPointer("density")
  CALL OK(ASSOCIATED(before, after), "ExpandMatProps: same target")
  CALL OK(after%GetName() .EQ. "rho", "ExpandMatProps: data kept")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
