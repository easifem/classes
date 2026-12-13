!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Check whether a material property name is present
!
! AbstractMaterial_ is abstract. The test uses an empty child type.
!
! The tests check that IsMaterialPresent:
!
! - is false on an object without properties,
! - is true for an added name and false for another name,
! - matches names exactly (case matters),
! - is false after Deallocate.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

TYPE(TestMaterial_) :: obj

CALL e%SetQuietMode(math%yes)
CALL AbstractMaterialInitiate(obj, name="steel")

! Test 1: no properties yet
BLOCK
  CALL OK(.NOT. obj%IsMaterialPresent("density"), &
          "IsMaterialPresent: empty object")
END BLOCK

! Test 2: added name and another name
BLOCK
  CALL obj%AddMaterial(name="density")
  CALL OK(obj%IsMaterialPresent("density"), &
          "IsMaterialPresent: added name")
  CALL OK(.NOT. obj%IsMaterialPresent("youngsModulus"), &
          "IsMaterialPresent: other name")
END BLOCK

! Test 3: names are case sensitive
BLOCK
  CALL OK(.NOT. obj%IsMaterialPresent("Density"), &
          "IsMaterialPresent: case sensitive")
END BLOCK

! Test 4: after Deallocate
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsMaterialPresent("density"), &
          "IsMaterialPresent: after Deallocate")
END BLOCK

END PROGRAM main
