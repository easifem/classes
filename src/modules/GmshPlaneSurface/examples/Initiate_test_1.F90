!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a plane surface with an outer loop only
!
! Initiate(outerloop, innerloops, indx) copies the outer loop, copies
! the inner loops and sets the surface tag indx. Here innerloops is
! an empty array, so the surface has no hole.
!
! The outer loop is curve loop 1 made of the lines 1, 2, 3 and 4.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE GmshCurveLoop_Class, ONLY: GmshCurveLoopPointer_
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurface_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshPlaneSurface_) :: obj
TYPE(GmshCurveLoop_) :: outerloop
TYPE(GmshCurveLoopPointer_) :: innerloops(0)

CALL e%SetQuietMode(math%yes)

CALL outerloop%Initiate(curveId=[1, 2, 3, 4], indx=1_I4B, &
                        reorient=.FALSE.)
CALL obj%Initiate(outerloop=outerloop, innerloops=innerloops, &
                  indx=3_I4B)

! Test 1: the surface tag
CALL OK(obj%GetIndx() .EQ. 3, "surface tag is 3")

! Test 2: the outer loop is a copy of outerloop
BLOCK
  TYPE(GmshCurveLoop_) :: loop
  loop = obj%GetOuterloop()
  CALL OK(loop%GetIndx() .EQ. 1_I4B, "outer loop tag is 1")
  CALL OK(ALL(loop%GetCurveId() .EQ. [1, 2, 3, 4]), &
          "outer loop curves are 1 to 4")
END BLOCK

! Test 3: no inner loop
CALL OK(SIZE(obj%GetInnerloops()) .EQ. 0_I4B, "no inner loop")

END PROGRAM main
