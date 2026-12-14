!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display of GmshCurveLoop

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshCurveLoop_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Display prints tag, reorient flag and curve ids
BLOCK
  CALL obj%Initiate(curveId=[1, 2, 3, 4], indx=1, reorient=math%no)
  CALL obj%Display("curve loop:")
  CALL OK(.TRUE., "Display of initiated object returns")
END BLOCK

END PROGRAM main
