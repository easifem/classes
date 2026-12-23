!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the list of solid material names from a toml table
!
! SolidMaterialNamesFromToml reads the key solidMaterialNames of a
! toml table. It reallocates materialNames and returns its size in
! tsize. The table [kernel] of SolidMaterial.toml lists "steel" and
! "rubber".
!
! The tests check:
!
! - tsize and the names,
! - a second call with an allocated materialNames gives the same.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE SolidMaterial_Class, ONLY: SolidMaterialNamesFromToml
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
TYPE(String), ALLOCATABLE :: names(:)
INTEGER(I4B) :: tsize, stat

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename="./SolidMaterial.toml")
node => NULL()
CALL toml_get(table, "kernel", node, requested=.FALSE., stat=stat)

! Test 1: names and size
BLOCK
  CALL SolidMaterialNamesFromToml(table=node, materialNames=names, &
                                  tsize=tsize)
  CALL OK(tsize .EQ. 2 .AND. SIZE(names) .EQ. 2, &
          "SolidMaterialNamesFromToml: tsize = 2")
  CALL OK(names(1)%chars() .EQ. "steel" .AND. &
          names(2)%chars() .EQ. "rubber", &
          "SolidMaterialNamesFromToml: names")
END BLOCK

! Test 2: materialNames already allocated
BLOCK
  CALL SolidMaterialNamesFromToml(table=node, materialNames=names, &
                                  tsize=tsize)
  CALL OK(tsize .EQ. 2 .AND. names(2)%chars() .EQ. "rubber", &
          "SolidMaterialNamesFromToml: second call")
END BLOCK

node => NULL()
DEALLOCATE (table)
IF (ALLOCATED(names)) DEALLOCATE (names)

END PROGRAM main
