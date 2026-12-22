!> author: Shion Shimizu
! date: 2026-12-22
! summary: GmshPointImportFromToml prints the array when printToml is true
!
! With printToml = yes, GmshPointImportFromToml(tomlName, filename)
! prints each table of the array [[points]] of toml/GmshPoint_test.toml
! to the screen ("toml config = points(1)" and its keys, and so on)
! before it reads the points. A missing key prints nothing and still
! gives a vector of size 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshPoint_Class, ONLY: GmshPointImportFromToml
USE GmshPoint_Class, ONLY: GmshPointPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/GmshPoint_test.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = yes prints the array and reads the points
BLOCK
  TYPE(GmshPointPointer_), ALLOCATABLE :: points(:)
  CALL GmshPointImportFromToml(obj=points, tomlName="points", &
                               filename=filename, printToml=math%yes)
  CALL OK(SIZE(points) .EQ. 3, "print yes: size")
  CALL OK(points(3)%ptr%GetIndx() .EQ. 3, "print yes: point 3 id")
  CALL FreePoints(points)
END BLOCK

! Test 2: a missing key with printToml = yes gives an empty vector
BLOCK
  TYPE(GmshPointPointer_), ALLOCATABLE :: points(:)
  CALL GmshPointImportFromToml(obj=points, tomlName="noSuchKey", &
                               filename=filename, printToml=math%yes)
  CALL OK(ALLOCATED(points), "missing key: allocated")
  CALL OK(SIZE(points) .EQ. 0, "missing key: size 0")
END BLOCK

CONTAINS

! Deallocate the points and the vector
SUBROUTINE FreePoints(points)
  TYPE(GmshPointPointer_), ALLOCATABLE, INTENT(INOUT) :: points(:)
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(points)
    IF (ASSOCIATED(points(ii)%ptr)) DEALLOCATE (points(ii)%ptr)
  END DO
  DEALLOCATE (points)
END SUBROUTINE FreePoints

END PROGRAM main
