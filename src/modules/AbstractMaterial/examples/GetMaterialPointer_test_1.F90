!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the UserFunction_ of a material property
!
! AbstractMaterial_ is abstract. The test uses an empty child type.
! GetMaterialPointer returns a pointer to the UserFunction_ stored for
! a name. The material still owns the target.
!
! The tests check that:
!
! - the pointer is associated,
! - two calls with the same name return the same target,
! - a change made through the pointer is seen by the next call.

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
TYPE(UserFunction_), POINTER :: p1, p2

CALL e%SetQuietMode(math%yes)
CALL AbstractMaterialInitiate(obj, name="steel")
CALL obj%AddMaterial(name="density")
CALL obj%AddMaterial(name="youngsModulus")

! Test 1: pointer is associated
BLOCK
  p1 => obj%GetMaterialPointer("youngsModulus")
  CALL OK(ASSOCIATED(p1), "GetMaterialPointer: associated")
END BLOCK

! Test 2: same name, same target
BLOCK
  p2 => obj%GetMaterialPointer("youngsModulus")
  CALL OK(ASSOCIATED(p1, p2), "GetMaterialPointer: same target")
END BLOCK

! Test 3: change through the pointer is kept
BLOCK
  CALL p1%SetName("E")
  p2 => obj%GetMaterialPointer("youngsModulus")
  CALL OK(p2%GetName() .EQ. "E", "GetMaterialPointer: change is kept")
END BLOCK

p1 => NULL()
p2 => NULL()
CALL obj%DEALLOCATE()
END PROGRAM main
