!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: ImportFromToml of GmshCurveLoop from a toml file
!
! Input: ImportFromToml_test_1.toml in this directory.
!
! Keys of a curve loop table:
! - id: tag of the loop, default 0 (Gmsh picks the tag)
! - line or curve: tags of the curves; line is read first
! - reorient: default false

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_1.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: all keys given, curves under "line"
BLOCK
  TYPE(GmshCurveLoop_) :: obj
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  CALL obj%ImportFromToml(tomlName="loop1", filename=filename)
  CALL OK(obj%GetIndx() .EQ. 2, "loop1: indx is 2")
  curveId = obj%GetCurveId()
  CALL OK(SIZE(curveId) .EQ. 4, "loop1: 4 curve ids")
  CALL OK(ALL(curveId .EQ. [1, 2, 3, 4]), "loop1: curve ids")
END BLOCK

! Test 2: curves under "curve", id takes its default 0
BLOCK
  TYPE(GmshCurveLoop_) :: obj
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  CALL obj%ImportFromToml(tomlName="loop2", filename=filename)
  CALL OK(obj%GetIndx() .EQ. 0, "loop2: default indx is 0")
  curveId = obj%GetCurveId()
  CALL OK(ALL(curveId .EQ. [5, -6, 7]), "loop2: curve ids")
END BLOCK

END PROGRAM main
