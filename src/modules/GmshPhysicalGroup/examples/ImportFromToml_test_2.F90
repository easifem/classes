!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a Gmsh physical group from a toml table
!
! ImportFromToml(table) reads the physical group from a toml table
! that the caller already has. Here the table comes from GetValue of
! TomlUtility; the key group holds:
!
!   [group]
!   dim = 2
!   id = 3
!   name = "domain"
!   tags = [1, 2]

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroup_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
                           "./toml/GmshPhysicalGroup_test.toml"
TYPE(GmshPhysicalGroup_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename=filename)
node => NULL()
CALL toml_get(table, "group", node)
CALL OK(ASSOCIATED(node), "table group found")

! Test 1: ImportFromToml(table) reads all keys
BLOCK
  CALL obj%ImportFromToml(table=node)
  CALL OK(obj%GetDim() .EQ. 2, "dim")
  CALL OK(obj%GetIndx() .EQ. 3, "id")
  CALL OK(obj%GetName() .EQ. "domain", "name")
  CALL OK(ALL(obj%GetTags() .EQ. [1, 2]), "tags")
END BLOCK

node => NULL()
DEALLOCATE (table)
END PROGRAM main
