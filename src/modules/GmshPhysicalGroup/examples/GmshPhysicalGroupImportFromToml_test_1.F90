!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a vector of Gmsh physical groups from toml
!
! GmshPhysicalGroupImportFromToml reads the array of tables [[groups]]
! of toml/GmshPhysicalGroup_test.toml. It allocates the vector and
! each pointer when they are not allocated. A missing key gives a
! vector of size 0.
!
! Test 1 passes a file name; Test 3 passes a toml table.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroupImportFromToml
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroupPointer_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
                           "./toml/GmshPhysicalGroup_test.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: two groups are read in order from the file
BLOCK
  TYPE(GmshPhysicalGroupPointer_), ALLOCATABLE :: groups(:)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  CALL GmshPhysicalGroupImportFromToml(obj=groups, tomlName="groups", &
                                       filename=filename)
  CALL OK(SIZE(groups) .EQ. 2, "size")
  isok = .TRUE.
  DO ii = 1, SIZE(groups)
    isok = isok .AND. ASSOCIATED(groups(ii)%ptr)
  END DO
  CALL OK(isok, "all pointers associated")
  CALL OK(groups(1)%ptr%GetIndx() .EQ. 1, "group 1: id")
  CALL OK(groups(1)%ptr%GetName() .EQ. "left", "group 1: name")
  CALL OK(groups(2)%ptr%GetDim() .EQ. 1, "group 2: dim")
  CALL OK(ALL(groups(2)%ptr%GetTags() .EQ. [2, 3]), "group 2: tags")
  CALL FreeGroups(groups)
END BLOCK

! Test 2: a missing key gives an empty vector
BLOCK
  TYPE(GmshPhysicalGroupPointer_), ALLOCATABLE :: groups(:)
  CALL GmshPhysicalGroupImportFromToml(obj=groups, &
                                       tomlName="noSuchKey", &
                                       filename=filename)
  CALL OK(ALLOCATED(groups), "missing key: allocated")
  CALL OK(SIZE(groups) .EQ. 0, "missing key: size 0")
END BLOCK

! Test 3: read the groups from a toml table
BLOCK
  TYPE(GmshPhysicalGroupPointer_), ALLOCATABLE :: groups(:)
  TYPE(toml_table), ALLOCATABLE :: table
  CALL GetValue(table=table, filename=filename)
  CALL GmshPhysicalGroupImportFromToml(obj=groups, table=table, &
                                       tomlName="groups")
  CALL OK(SIZE(groups) .EQ. 2, "table: size")
  CALL OK(groups(2)%ptr%GetName() .EQ. "right", "table: group 2 name")
  CALL FreeGroups(groups)
  DEALLOCATE (table)
END BLOCK

CONTAINS

! Deallocate the groups and the vector
SUBROUTINE FreeGroups(groups)
  TYPE(GmshPhysicalGroupPointer_), ALLOCATABLE, INTENT(INOUT) :: groups(:)
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(groups)
    IF (ASSOCIATED(groups(ii)%ptr)) DEALLOCATE (groups(ii)%ptr)
  END DO
  DEALLOCATE (groups)
END SUBROUTINE FreeGroups

END PROGRAM main
