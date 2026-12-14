!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a plane surface with a hole
!
! Initiate(outerloop, innerloops, indx) copies the outer loop and each
! associated inner loop. The surface keeps its own copies, so changing
! the input loops later does not change the surface.
!
! The outer loop is curve loop 1 (lines 1 to 4). The hole is curve
! loop 2 (lines 5 to 8).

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
TYPE(GmshCurveLoop_), TARGET :: hole
TYPE(GmshCurveLoopPointer_) :: innerloops(1)

CALL e%SetQuietMode(math%yes)

CALL outerloop%Initiate(curveId=[1, 2, 3, 4], indx=1_I4B, &
                        reorient=.FALSE.)
CALL hole%Initiate(curveId=[5, 6, 7, 8], indx=2_I4B, reorient=.FALSE.)
innerloops(1)%ptr => hole

CALL obj%Initiate(outerloop=outerloop, innerloops=innerloops, &
                  indx=5_I4B)

! Test 1: one inner loop, copied from hole
BLOCK
  TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: loops(:)
  loops = obj%GetInnerloops()
  CALL OK(SIZE(loops) .EQ. 1_I4B, "one inner loop")
  CALL OK(loops(1)%ptr%GetIndx() .EQ. 2_I4B, "inner loop tag is 2")
  CALL OK(ALL(loops(1)%ptr%GetCurveId() .EQ. [5, 6, 7, 8]), &
          "inner loop curves are 5 to 8")
END BLOCK

! Test 2: the surface holds a copy, not the input loop
BLOCK
  CLASS(GmshCurveLoop_), POINTER :: ptr
  CALL hole%SetIndx(9_I4B)
  ptr => obj%GetInnerloopPointer(1_I4B)
  CALL OK(ptr%GetIndx() .EQ. 2_I4B, "copy is not changed")
  ptr => NULL()
END BLOCK

innerloops(1)%ptr => NULL()
END PROGRAM main
