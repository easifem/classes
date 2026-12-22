!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy of GmshCurveLoop

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshCurveLoop_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(curveId=[1, 2, 3, 4], indx=3, reorient=math%yes)

! Test 1: Copy gives the same tag and curve ids
BLOCK
  TYPE(GmshCurveLoop_) :: obj2
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  CALL obj2%Copy(obj)
  CALL OK(obj2%GetIndx() .EQ. 3, "Copy: indx")
  curveId = obj2%GetCurveId()
  CALL OK(ALL(curveId .EQ. [1, 2, 3, 4]), "Copy: curve ids")
END BLOCK

! Test 2: the copy is independent of the source
BLOCK
  TYPE(GmshCurveLoop_) :: obj2
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  CALL obj2%Copy(obj)
  CALL obj2%SetCurveId(curveId=[9])
  CALL obj2%SetIndx(indx=9)
  curveId = obj%GetCurveId()
  CALL OK(ALL(curveId .EQ. [1, 2, 3, 4]), "Copy: source curve ids kept")
  CALL OK(obj%GetIndx() .EQ. 3, "Copy: source indx kept")
END BLOCK

! Test 3: Copy of a new object gives no curve ids
BLOCK
  TYPE(GmshCurveLoop_) :: empty, obj2
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  CALL obj2%Copy(obj)
  CALL obj2%Copy(empty)
  curveId = obj2%GetCurveId()
  CALL OK(SIZE(curveId) .EQ. 0, "Copy of new object: no curve ids")
  CALL OK(obj2%GetIndx() .EQ. 0, "Copy of new object: indx 0")
END BLOCK

END PROGRAM main
