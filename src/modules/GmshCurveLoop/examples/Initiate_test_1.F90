!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate, GetCurveId and GetIndx of GmshCurveLoop

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: a new object has tag 0 and no curves
BLOCK
  TYPE(GmshCurveLoop_) :: obj
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  CALL OK(obj%GetIndx() .EQ. 0, "new object: indx is 0")
  curveId = obj%GetCurveId()
  CALL OK(SIZE(curveId) .EQ. 0, "new object: no curve ids")
END BLOCK

! Test 2: Initiate stores the curve ids and the tag
BLOCK
  TYPE(GmshCurveLoop_) :: obj
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  CALL obj%Initiate(curveId=[1, 2, 3, 4], indx=5, reorient=math%no)
  CALL OK(obj%GetIndx() .EQ. 5, "Initiate: indx is 5")
  curveId = obj%GetCurveId()
  CALL OK(SIZE(curveId) .EQ. 4, "Initiate: 4 curve ids")
  CALL OK(ALL(curveId .EQ. [1, 2, 3, 4]), "Initiate: curve ids")
END BLOCK

! Test 3: negative curve ids (reversed curves) are kept as given
BLOCK
  TYPE(GmshCurveLoop_) :: obj
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  CALL obj%Initiate(curveId=[1, -2, 3], indx=0, reorient=math%yes)
  CALL OK(obj%GetIndx() .EQ. 0, "Initiate: indx 0 (auto tag)")
  curveId = obj%GetCurveId()
  CALL OK(ALL(curveId .EQ. [1, -2, 3]), "Initiate: signed curve ids")
END BLOCK

! Test 4: a second Initiate replaces the curve ids
BLOCK
  TYPE(GmshCurveLoop_) :: obj
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  CALL obj%Initiate(curveId=[1, 2, 3, 4], indx=1, reorient=math%no)
  CALL obj%Initiate(curveId=[7, 8], indx=2, reorient=math%no)
  curveId = obj%GetCurveId()
  CALL OK(SIZE(curveId) .EQ. 2, "re-Initiate: 2 curve ids")
  CALL OK(ALL(curveId .EQ. [7, 8]), "re-Initiate: curve ids")
  CALL OK(obj%GetIndx() .EQ. 2, "re-Initiate: indx is 2")
END BLOCK

END PROGRAM main
