!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the list of porous material names from a toml table
!
! PorousMaterialNamesFromToml reads the key porousMaterialNames (note
! the lowercase p) of a toml table. It reallocates materialNames and
! returns its size in tsize. The test reads the table [kernel] of
! PorousMaterial.toml.
!
! The tests check:
!
! - tsize and the size of materialNames,
! - the names, in the order of the file,
! - an allocated materialNames is replaced, not appended to.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE PorousMaterial_Class, ONLY: PorousMaterialNamesFromToml
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
TYPE(String), ALLOCATABLE :: materialNames(:)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename="./PorousMaterial.toml")
node => NULL()
CALL toml_get(table, "kernel", node)

! Test 1: size and names
BLOCK
  CALL PorousMaterialNamesFromToml(table=node, &
                                   materialNames=materialNames, &
                                   tsize=tsize)
  CALL OK(tsize .EQ. 2, "PorousMaterialNamesFromToml: tsize = 2")
  CALL OK(SIZE(materialNames) .EQ. 2, &
          "PorousMaterialNamesFromToml: SIZE(materialNames) = 2")
  CALL OK(materialNames(1)%chars() .EQ. "sand", &
          "PorousMaterialNamesFromToml: name 1")
  CALL OK(materialNames(2)%chars() .EQ. "clay", &
          "PorousMaterialNamesFromToml: name 2")
END BLOCK

! Test 2: an allocated materialNames is replaced
BLOCK
  DEALLOCATE (materialNames)
  ALLOCATE (materialNames(5))
  CALL PorousMaterialNamesFromToml(table=node, &
                                   materialNames=materialNames, &
                                   tsize=tsize)
  CALL OK(tsize .EQ. 2 .AND. SIZE(materialNames) .EQ. 2, &
          "PorousMaterialNamesFromToml: old array replaced")
END BLOCK

node => NULL()
DEALLOCATE (table)
END PROGRAM main
