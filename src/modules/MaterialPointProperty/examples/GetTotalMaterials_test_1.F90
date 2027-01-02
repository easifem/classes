!> author: Shion Shimizu
! date: 2027-01-01
! summary: GetTotalMaterials gives the number of solid materials
!
! The result is 0 for a new object, 2 after SetMaterials with two materials
! and 0 after DEALLOCATE.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MaterialPointProperty_Class, ONLY: MaterialPointProperty_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFile = "MaterialPointProperty_test.toml"
TYPE(SolidMaterial_), TARGET :: solid1, solid2
TYPE(SolidMaterialPointer_) :: mats(2)
TYPE(MaterialPointProperty_) :: obj

CALL e%SetQuietMode(math%yes)
CALL solid1%ImportFromToml(tomlName="varying", filename=tomlFile)
CALL solid2%ImportFromToml(tomlName="plastic", filename=tomlFile)
mats(1)%ptr => solid1
mats(2)%ptr => solid2

CALL OK(obj%GetTotalMaterials() .EQ. 0, "new object: 0")
CALL obj%SetMaterials(materials=mats, medium=1)
CALL OK(obj%GetTotalMaterials() .EQ. 2, "after SetMaterials: 2")
CALL obj%DEALLOCATE()
CALL OK(obj%GetTotalMaterials() .EQ. 0, "after DEALLOCATE: 0")
END PROGRAM main
