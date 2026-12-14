!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a vector of Gmsh lines from a toml file
!
! GmshLineImportFromToml reads the array of tables [[lines]] of
! toml/GmshLine_test.toml (the four edges of a square). It allocates
! the vector and each pointer when they are not allocated. A missing
! key gives a vector of size 0.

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

! Test 1: four lines are read in order
BLOCK
  TYPE(GmshLinePointer_), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  CALL GmshLineImportFromToml(obj=lines, tomlName="lines", &
                              filename=filename)
  CALL OK(SIZE(lines) .EQ. 4, "size")
  isok = .TRUE.
  DO ii = 1, SIZE(lines)
    isok = isok .AND. ASSOCIATED(lines(ii)%ptr)
  END DO
  CALL OK(isok, "all pointers associated")
  isok = .TRUE.
  DO ii = 1, SIZE(lines)
    isok = isok .AND. (lines(ii)%ptr%GetIndx() .EQ. ii)
  END DO
  CALL OK(isok, "ids are 1 to 4")
  CALL OK(ALL(lines(2)%ptr%GetPointId() .EQ. [2, 3]), "line 2: pointId")
  CALL OK(ALL(lines(4)%ptr%GetPointId() .EQ. [4, 1]), "line 4: pointId")
  CALL FreeLines(lines)
END BLOCK

! Test 2: a missing key gives an empty vector
BLOCK
  TYPE(GmshLinePointer_), ALLOCATABLE :: lines(:)
  CALL GmshLineImportFromToml(obj=lines, tomlName="noSuchKey", &
                              filename=filename)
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
