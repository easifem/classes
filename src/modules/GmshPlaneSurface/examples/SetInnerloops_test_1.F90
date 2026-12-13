!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set all inner loops of a plane surface
!
! SetInnerloops(innerloops) sets the number of inner loops to
! SIZE(innerloops) and copies each associated loop. An entry whose
! pointer is not associated is skipped. GetInnerloops returns
! pointers to the stored copies.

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
TYPE(GmshCurveLoop_), TARGET :: hole1, hole2
TYPE(GmshCurveLoopPointer_) :: innerloops(2)
TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: loops(:)

CALL e%SetQuietMode(math%yes)

CALL hole1%Initiate(curveId=[5, 6, 7, 8], indx=2_I4B, reorient=.FALSE.)
CALL hole2%Initiate(curveId=[9, 10, 11], indx=3_I4B, reorient=.FALSE.)
innerloops(1)%ptr => hole1
innerloops(2)%ptr => hole2

! Test 1: two inner loops
CALL obj%SetInnerloops(innerloops)
loops = obj%GetInnerloops()
CALL OK(SIZE(loops) .EQ. 2_I4B, "two inner loops")
CALL OK(loops(1)%ptr%GetIndx() .EQ. 2_I4B, "inner loop 1 has tag 2")
CALL OK(loops(2)%ptr%GetIndx() .EQ. 3_I4B, "inner loop 2 has tag 3")

! Test 2: the stored loops are copies
CALL OK(.NOT. ASSOCIATED(loops(1)%ptr, hole1), "loop 1 is a copy")

! Test 3: an empty list removes the inner loops
BLOCK
  TYPE(GmshCurveLoopPointer_) :: none(0)
  CALL obj%SetInnerloops(none)
  CALL OK(SIZE(obj%GetInnerloops()) .EQ. 0_I4B, "no inner loop")
END BLOCK

innerloops(1)%ptr => NULL()
innerloops(2)%ptr => NULL()
END PROGRAM main
