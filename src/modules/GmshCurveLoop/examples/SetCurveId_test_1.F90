!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetCurveId and SetIndx of GmshCurveLoop

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshCurveLoop_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(curveId=[1, 2, 3, 4], indx=1, reorient=math%no)

! Test 1: SetCurveId replaces the curve ids and keeps the tag
BLOCK
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  CALL obj%SetCurveId(curveId=[10, 11, 12])
  curveId = obj%GetCurveId()
  CALL OK(SIZE(curveId) .EQ. 3, "SetCurveId: 3 curve ids")
  CALL OK(ALL(curveId .EQ. [10, 11, 12]), "SetCurveId: curve ids")
  CALL OK(obj%GetIndx() .EQ. 1, "SetCurveId: indx unchanged")
END BLOCK

! Test 2: SetIndx changes the tag and keeps the curve ids
BLOCK
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  CALL obj%SetIndx(indx=7)
  CALL OK(obj%GetIndx() .EQ. 7, "SetIndx: indx is 7")
  curveId = obj%GetCurveId()
  CALL OK(ALL(curveId .EQ. [10, 11, 12]), "SetIndx: curve ids unchanged")
END BLOCK

! Test 3: SetCurveId on a new object
BLOCK
  TYPE(GmshCurveLoop_) :: obj2
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  CALL obj2%SetCurveId(curveId=[3, 4])
  curveId = obj2%GetCurveId()
  CALL OK(ALL(curveId .EQ. [3, 4]), "SetCurveId on new object")
  CALL OK(obj2%GetIndx() .EQ. 0, "SetCurveId on new object: indx 0")
END BLOCK

END PROGRAM main
