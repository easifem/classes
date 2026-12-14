!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Append inner loops to a plane surface
!
! AddInnerloop(innerloop) appends a copy of innerloop to the inner
! loops. If the array is full, it grows the array and keeps the loops
! already stored.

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
TYPE(GmshCurveLoop_), TARGET :: hole1, hole2, hole3
TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: loops(:)

CALL e%SetQuietMode(math%yes)

CALL hole1%Initiate(curveId=[5, 6, 7, 8], indx=2_I4B, reorient=.FALSE.)
CALL hole2%Initiate(curveId=[9, 10, 11], indx=3_I4B, reorient=.FALSE.)
CALL hole3%Initiate(curveId=[12, 13, 14], indx=4_I4B, reorient=.FALSE.)

! Test 1: add to a new surface
CALL obj%AddInnerloop(hole1)
loops = obj%GetInnerloops()
CALL OK(SIZE(loops) .EQ. 1_I4B, "one inner loop")
CALL OK(loops(1)%ptr%GetIndx() .EQ. 2_I4B, "loop 1 has tag 2")

! Test 2: add a second loop; the first one is kept
CALL obj%AddInnerloop(hole2)
loops = obj%GetInnerloops()
CALL OK(SIZE(loops) .EQ. 2_I4B, "two inner loops")
CALL OK(loops(1)%ptr%GetIndx() .EQ. 2_I4B, "loop 1 is kept")
CALL OK(loops(2)%ptr%GetIndx() .EQ. 3_I4B, "loop 2 has tag 3")

! Test 3: add into free capacity after shrinking
CALL obj%AllocateInnerloops(tsize=1_I4B)
CALL obj%AddInnerloop(hole3)
loops = obj%GetInnerloops()
CALL OK(SIZE(loops) .EQ. 2_I4B, "two inner loops after shrink")
CALL OK(loops(2)%ptr%GetIndx() .EQ. 4_I4B, "loop 2 now has tag 4")

END PROGRAM main
