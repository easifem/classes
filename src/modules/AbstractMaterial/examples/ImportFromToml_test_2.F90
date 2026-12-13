!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a material from a toml table
!
! AbstractMaterial_ is abstract. The test uses an empty child type.
! The toml file is parsed into a table first. Its sub-table
! [material] is passed to ImportFromToml(table) (obj_ImportFromToml1).
! The call deallocates the object first, so earlier properties go.
!
! The tests check:
!
! - the properties of the table are present,
! - a property added before the import is removed.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

TYPE(TestMaterial_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, stat

CALL e%SetQuietMode(math%yes)
CALL AbstractMaterialInitiate(obj, name="old")
CALL obj%AddMaterial(name="oldProperty")

CALL GetValue(table=table, filename="./AbstractMaterial.toml")
node => NULL()
CALL toml_get(table, "material", node, origin=origin, &
              requested=.FALSE., stat=stat)

! Test 1: the sub-table was found
BLOCK
  CALL OK(ASSOCIATED(node), "ImportFromToml1: [material] found")
END BLOCK

CALL obj%ImportFromToml(table=node)

! Test 2: properties of the table
BLOCK
  CALL OK(obj%IsMaterialPresent("youngsModulus"), &
          "ImportFromToml1: youngsModulus present")
  CALL OK(obj%IsMaterialPresent("rho"), "ImportFromToml1: rho present")
END BLOCK

! Test 3: earlier property removed
BLOCK
  CALL OK(.NOT. obj%IsMaterialPresent("oldProperty"), &
          "ImportFromToml1: old property removed")
END BLOCK

node => NULL()
DEALLOCATE (table)
CALL obj%DEALLOCATE()
END PROGRAM main
