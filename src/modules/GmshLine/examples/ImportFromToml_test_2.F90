!> author: Shion Shimizu
! date: 2026-12-22
! summary: Import a Gmsh line whose point key has the wrong size
!
! The key `point` must hold exactly two point tags. The file
! toml/GmshLine_test.toml has the tables:
!
!- [long]: point = [1, 2, ..., 8] and id = 4,
!- [short]: point = [5] and id = 6.
!
! A debug build reports an error for both. The import keeps the first
! two tags and sets a missing tag to 0. It never writes past the two
! point tags of the line.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GmshLine_Class, ONLY: GmshLine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/GmshLine_test.toml"
TYPE(GmshLine_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: more than two tags; the first two are used
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%ImportFromToml(tomlName="long", filename=filename)
#ifdef DEBUG_VER
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, "long: debug error")
#endif
  CALL OK(ALL(obj%GetPointId() .EQ. [1, 2]), "long: pointId")
  CALL OK(obj%GetIndx() .EQ. 4, "long: id")
END BLOCK

! Test 2: one tag; the second one is 0
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%ImportFromToml(tomlName="short", filename=filename)
#ifdef DEBUG_VER
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, "short: debug error")
#endif
  CALL OK(ALL(obj%GetPointId() .EQ. [5, 0]), "short: pointId")
  CALL OK(obj%GetIndx() .EQ. 6, "short: id")
END BLOCK

CALL e%SetStopOnError(math%yes)

END PROGRAM main
