!> author: Shion Shimizu
! date: 2026-12-22
! summary: GmshCurveLoopImportFromToml with a missing array
!
! The array `noSuchKey` is not in ImportFromToml_test_1.toml. An
! allocated vector then does not change, and a vector that is not
! allocated gets size zero. Neither case is an error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoopImportFromToml
USE GmshCurveLoop_Class, ONLY: GmshCurveLoopPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_1.toml"
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
nerr = e%GetCounter(EXCEPTION_ERROR)

! Test 1: an allocated vector does not change
BLOCK
  TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: loops(:)
  ALLOCATE (loops(2))
  CALL GmshCurveLoopImportFromToml(obj=loops, tomlName="noSuchKey", &
                                   filename=filename)
  CALL OK(ALLOCATED(loops), "allocated: still allocated")
  CALL OK(SIZE(loops) .EQ. 2, "allocated: size 2")
  CALL OK(.NOT. ASSOCIATED(loops(1)%ptr), "allocated: no new loop")
END BLOCK

! Test 2: a vector that is not allocated gets size zero
BLOCK
  TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: loops(:)
  CALL GmshCurveLoopImportFromToml(obj=loops, tomlName="noSuchKey", &
                                   filename=filename)
  CALL OK(ALLOCATED(loops), "not allocated: allocated")
  CALL OK(SIZE(loops) .EQ. 0, "not allocated: size 0")
END BLOCK

! Test 3: no error was raised
BLOCK
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "no error")
END BLOCK

END PROGRAM main
