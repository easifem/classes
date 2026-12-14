!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GmshCurveLoopImportFromToml reads a vector of curve loops
!
! Input: ImportFromToml_test_1.toml in this directory, array of tables
! [[curveLoop]] with three loops.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoopImportFromToml
USE GmshCurveLoop_Class, ONLY: GmshCurveLoopPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_1.toml"
TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: loops(:)

CALL e%SetQuietMode(math%yes)

! Test 1: reading the [[curveLoop]] array from the file
BLOCK
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  LOGICAL :: isok
  INTEGER(I4B) :: ii

  CALL GmshCurveLoopImportFromToml(obj=loops, tomlName="curveLoop", &
                                   filename=filename)
  CALL OK(ALLOCATED(loops), "loops allocated")
  CALL OK(SIZE(loops) .EQ. 3, "3 curve loops")

  isok = .TRUE.
  DO ii = 1, SIZE(loops)
    isok = isok .AND. ASSOCIATED(loops(ii)%ptr)
  END DO
  CALL OK(isok, "all pointers associated")

  CALL OK(loops(1)%ptr%GetIndx() .EQ. 1, "loop 1: indx 1")
  curveId = loops(1)%ptr%GetCurveId()
  CALL OK(ALL(curveId .EQ. [1, 2, 3, 4]), "loop 1: curve ids")

  CALL OK(loops(2)%ptr%GetIndx() .EQ. 2, "loop 2: indx 2")
  curveId = loops(2)%ptr%GetCurveId()
  CALL OK(ALL(curveId .EQ. [5, 6]), "loop 2: curve ids")

  CALL OK(loops(3)%ptr%GetIndx() .EQ. 0, "loop 3: default indx 0")
  curveId = loops(3)%ptr%GetCurveId()
  CALL OK(ALL(curveId .EQ. [8, 9, 10]), "loop 3: curve ids")
END BLOCK

! clean up
BLOCK
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(loops)
    IF (ASSOCIATED(loops(ii)%ptr)) DEALLOCATE (loops(ii)%ptr)
  END DO
  DEALLOCATE (loops)
END BLOCK

! Test 2: a missing key gives a vector of size zero
BLOCK
  CALL GmshCurveLoopImportFromToml(obj=loops, tomlName="noSuchKey", &
                                   filename=filename)
  CALL OK(ALLOCATED(loops), "missing key: allocated")
  CALL OK(SIZE(loops) .EQ. 0, "missing key: size 0")
  DEALLOCATE (loops)
END BLOCK

END PROGRAM main
