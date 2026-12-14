!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Allocate space for the inner loops of a plane surface
!
! AllocateInnerloops(tsize) sets the number of inner loops to tsize.
! If tsize is larger than the capacity, it reallocates the array of
! pointers. If it is not larger, it keeps the array and only changes
! the number of inner loops. The new pointers are not associated;
! SetInnerloop fills them.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoopPointer_
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurface_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshPlaneSurface_) :: obj
TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: loops(:)

CALL e%SetQuietMode(math%yes)

! Test 1: a new surface has no inner loop
loops = obj%GetInnerloops()
CALL OK(SIZE(loops) .EQ. 0_I4B, "no inner loop")

! Test 2: room for two inner loops, not yet set
CALL obj%AllocateInnerloops(tsize=2_I4B)
loops = obj%GetInnerloops()
CALL OK(SIZE(loops) .EQ. 2_I4B, "two inner loops")
CALL OK(.NOT. ASSOCIATED(loops(1)%ptr) .AND. &
        .NOT. ASSOCIATED(loops(2)%ptr), "pointers are not associated")

! Test 3: a smaller size keeps the array
CALL obj%AllocateInnerloops(tsize=1_I4B)
CALL OK(SIZE(obj%GetInnerloops()) .EQ. 1_I4B, "one inner loop")

! Test 4: a larger size reallocates
CALL obj%AllocateInnerloops(tsize=3_I4B)
CALL OK(SIZE(obj%GetInnerloops()) .EQ. 3_I4B, "three inner loops")

END PROGRAM main
