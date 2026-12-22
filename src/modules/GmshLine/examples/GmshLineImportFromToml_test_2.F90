!> author: Shion Shimizu
! date: 2026-12-22
! summary: GmshLineImportFromToml prints the array when printToml is true
!
! With printToml = yes, GmshLineImportFromToml(tomlName, filename)
! prints each table of the array [[lines]] of toml/GmshLine_test.toml
! to the screen ("toml config = lines(1)" and its keys, and so on)
! before it reads the lines. A missing key prints nothing and still
! gives a vector of size 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshLine_Class, ONLY: GmshLineImportFromToml
USE GmshLine_Class, ONLY: GmshLinePointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/GmshLine_test.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = yes prints the array and reads the lines
BLOCK
  TYPE(GmshLinePointer_), ALLOCATABLE :: lines(:)
  CALL GmshLineImportFromToml(obj=lines, tomlName="lines", &
                              filename=filename, printToml=math%yes)
  CALL OK(SIZE(lines) .EQ. 4, "print yes: size")
  CALL OK(ALL(lines(4)%ptr%GetPointId() .EQ. [4, 1]), &
          "print yes: line 4 pointId")
  CALL FreeLines(lines)
END BLOCK

! Test 2: a missing key with printToml = yes gives an empty vector
BLOCK
  TYPE(GmshLinePointer_), ALLOCATABLE :: lines(:)
  CALL GmshLineImportFromToml(obj=lines, tomlName="noSuchKey", &
                              filename=filename, printToml=math%yes)
  CALL OK(ALLOCATED(lines), "missing key: allocated")
  CALL OK(SIZE(lines) .EQ. 0, "missing key: size 0")
END BLOCK

CONTAINS

! Deallocate the lines and the vector
SUBROUTINE FreeLines(lines)
  TYPE(GmshLinePointer_), ALLOCATABLE, INTENT(INOUT) :: lines(:)
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(lines)
    IF (ASSOCIATED(lines(ii)%ptr)) DEALLOCATE (lines(ii)%ptr)
  END DO
  DEALLOCATE (lines)
END SUBROUTINE FreeLines

END PROGRAM main
