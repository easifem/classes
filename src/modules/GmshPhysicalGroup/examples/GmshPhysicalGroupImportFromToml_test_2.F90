!> author: Shion Shimizu
! date: 2026-12-22
! summary: GmshPhysicalGroupImportFromToml prints the array when printToml
!
! With printToml = yes, GmshPhysicalGroupImportFromToml(tomlName,
! filename) prints each table of the array [[groups]] of
! toml/GmshPhysicalGroup_test.toml to the screen ("toml config =
! groups(1)" and its keys, and so on) before it reads the groups. A
! missing key prints nothing and still gives a vector of size 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroupImportFromToml
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroupPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
                           "./toml/GmshPhysicalGroup_test.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = yes prints the array and reads the groups
BLOCK
  TYPE(GmshPhysicalGroupPointer_), ALLOCATABLE :: groups(:)
  CALL GmshPhysicalGroupImportFromToml(obj=groups, tomlName="groups", &
                                       filename=filename, &
                                       printToml=math%yes)
  CALL OK(SIZE(groups) .EQ. 2, "print yes: size")
  CALL OK(groups(2)%ptr%GetName() .EQ. "right", "print yes: name 2")
  CALL FreeGroups(groups)
END BLOCK

! Test 2: a missing key with printToml = yes gives an empty vector
BLOCK
  TYPE(GmshPhysicalGroupPointer_), ALLOCATABLE :: groups(:)
  CALL GmshPhysicalGroupImportFromToml(obj=groups, tomlName="noSuchKey", &
                                       filename=filename, &
                                       printToml=math%yes)
  CALL OK(ALLOCATED(groups), "missing key: allocated")
  CALL OK(SIZE(groups) .EQ. 0, "missing key: size 0")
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
