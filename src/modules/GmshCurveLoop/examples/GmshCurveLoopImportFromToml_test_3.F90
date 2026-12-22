!> author: Shion Shimizu
! date: 2026-12-22
! summary: GmshCurveLoopImportFromToml prints the array when printToml
!
! Input: ImportFromToml_test_1.toml in this directory.
!
! With printToml = yes, GmshCurveLoopImportFromToml(tomlName, filename)
! prints each table of the array [[curveLoop]] to the screen
! ("toml config = curveLoop(1)" and its keys, and so on) before it
! reads the loops. A missing key prints nothing and still gives a
! vector of size 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoopImportFromToml
USE GmshCurveLoop_Class, ONLY: GmshCurveLoopPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_1.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = yes prints the array and reads the loops
BLOCK
  TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: loops(:)
  CALL GmshCurveLoopImportFromToml(obj=loops, tomlName="curveLoop", &
                                   filename=filename, printToml=math%yes)
  CALL OK(SIZE(loops) .EQ. 3, "print yes: size")
  CALL OK(ALL(loops(3)%ptr%GetCurveId() .EQ. [8, 9, 10]), &
          "print yes: loop 3 curve ids")
  CALL FreeLoops(loops)
END BLOCK

! Test 2: a missing key with printToml = yes gives an empty vector
BLOCK
  TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: loops(:)
  CALL GmshCurveLoopImportFromToml(obj=loops, tomlName="noSuchKey", &
                                   filename=filename, printToml=math%yes)
  CALL OK(ALLOCATED(loops), "missing key: allocated")
  CALL OK(SIZE(loops) .EQ. 0, "missing key: size 0")
END BLOCK

CONTAINS

! Deallocate the loops and the vector
SUBROUTINE FreeLoops(loops)
  TYPE(GmshCurveLoopPointer_), ALLOCATABLE, INTENT(INOUT) :: loops(:)
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(loops)
    IF (ASSOCIATED(loops(ii)%ptr)) DEALLOCATE (loops(ii)%ptr)
  END DO
  DEALLOCATE (loops)
END SUBROUTINE FreeLoops

END PROGRAM main
