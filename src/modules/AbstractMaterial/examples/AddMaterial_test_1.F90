!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add material properties one name at a time
!
! AbstractMaterial_ is abstract. The test uses an empty child type.
! AddMaterial(name) registers a property name and allocates an empty
! UserFunction_ for it (obj_AddMaterial1).
!
! The tests check that:
!
! - each added name is present and a missing name is not,
! - each name gets its own UserFunction_.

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

! Test 1: added names are present
BLOCK
  CALL obj%AddMaterial(name="youngsModulus")
  CALL obj%AddMaterial(name="density")
  CALL OK(obj%IsMaterialPresent("youngsModulus"), &
          "AddMaterial1: youngsModulus present")
  CALL OK(obj%IsMaterialPresent("density"), &
          "AddMaterial1: density present")
  CALL OK(.NOT. obj%IsMaterialPresent("poissonRatio"), &
          "AddMaterial1: poissonRatio absent")
END BLOCK

! Test 2: each name has its own UserFunction_
BLOCK
  TYPE(UserFunction_), POINTER :: p1, p2
  p1 => obj%GetMaterialPointer("youngsModulus")
  p2 => obj%GetMaterialPointer("density")
  CALL OK(ASSOCIATED(p1) .AND. ASSOCIATED(p2), &
          "AddMaterial1: pointers associated")
  CALL OK(.NOT. ASSOCIATED(p1, p2), "AddMaterial1: distinct targets")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
