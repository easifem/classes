!> author: Shion Shimizu
! date: 2026-12-22
! summary: SetReorient and GetReorient of GmshCurveLoop
!
! SetReorient sets the reorient flag of the loop and GetReorient reads
! it back. A new loop has the flag `.FALSE.`. The flag does not change
! the curve ids or the tag.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshCurveLoop_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new loop is not reoriented
BLOCK
  CALL OK(.NOT. obj%GetReorient(), "default reorient")
END BLOCK

CALL obj%Initiate(curveId=[1, 2, 3], indx=7, reorient=math%no)

! Test 2: SetReorient sets the flag and keeps the other data
BLOCK
  CALL obj%SetReorient(math%yes)
  CALL OK(obj%GetReorient(), "SetReorient: true")
  CALL OK(ALL(obj%GetCurveId() .EQ. [1, 2, 3]), "SetReorient: curveId kept")
  CALL OK(obj%GetIndx() .EQ. 7, "SetReorient: indx kept")
END BLOCK

! Test 3: SetReorient clears the flag
BLOCK
  CALL obj%SetReorient(math%no)
  CALL OK(.NOT. obj%GetReorient(), "SetReorient: false")
END BLOCK

! Test 4: Initiate sets the flag that GetReorient reads
BLOCK
  CALL obj%Initiate(curveId=[4, 5, 6], indx=8, reorient=math%yes)
  CALL OK(obj%GetReorient(), "Initiate: reorient")
END BLOCK

END PROGRAM main
