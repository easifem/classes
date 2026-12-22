!> author: Shion Shimizu
! date: 2026-12-22
! summary: AllocateInnerloops keeps the loops; Deallocate frees them
!
! The surface owns copies of its inner loops. AllocateInnerloops keeps
! them when it grows the storage. Deallocate frees them and resets the
! surface: no curve ids in the outer loop, no inner loops and the id 0.
! A surface in a BLOCK frees its loops when the BLOCK ends (finalizer).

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
TYPE(GmshCurveLoop_), TARGET :: outer, hole1, hole2
TYPE(GmshCurveLoopPointer_) :: holes(2)

CALL e%SetQuietMode(math%yes)

CALL outer%Initiate(curveId=[1, 2, 3, 4], indx=1_I4B, reorient=.FALSE.)
CALL hole1%Initiate(curveId=[5, 6, 7, 8], indx=2_I4B, reorient=.FALSE.)
CALL hole2%Initiate(curveId=[9, 10, 11], indx=3_I4B, reorient=.FALSE.)
holes(1)%ptr => hole1
holes(2)%ptr => hole2

CALL obj%Initiate(outerloop=outer, innerloops=holes, indx=7_I4B)

! Test 1: growing the storage keeps the loops
BLOCK
  TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: loops(:)
  CALL obj%AllocateInnerloops(tsize=3_I4B)
  loops = obj%GetInnerloops()
  CALL OK(SIZE(loops) .EQ. 3, "grow: three entries")
  CALL OK(ASSOCIATED(loops(1)%ptr), "grow: loop 1 kept")
  CALL OK(ASSOCIATED(loops(2)%ptr), "grow: loop 2 kept")
  CALL OK(loops(1)%ptr%GetIndx() .EQ. 2, "grow: loop 1 has tag 2")
  CALL OK(loops(2)%ptr%GetIndx() .EQ. 3, "grow: loop 2 has tag 3")
  CALL OK(.NOT. ASSOCIATED(loops(3)%ptr), "grow: entry 3 is empty")
END BLOCK

! Test 2: Deallocate resets the surface
BLOCK
  TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: loops(:)
  TYPE(GmshCurveLoop_) :: loop
  CALL obj%DEALLOCATE()
  loops = obj%GetInnerloops()
  CALL OK(SIZE(loops) .EQ. 0, "Deallocate: no inner loops")
  CALL OK(obj%GetIndx() .EQ. 0, "Deallocate: id is 0")
  loop = obj%GetOuterloop()
  CALL OK(SIZE(loop%GetCurveId()) .EQ. 0, "Deallocate: no outer curves")
END BLOCK

! Test 3: the surface can be used again after Deallocate
BLOCK
  TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: loops(:)
  CALL obj%Initiate(outerloop=outer, innerloops=holes, indx=8_I4B)
  loops = obj%GetInnerloops()
  CALL OK(SIZE(loops) .EQ. 2, "again: two inner loops")
  CALL OK(loops(2)%ptr%GetIndx() .EQ. 3, "again: loop 2 has tag 3")
END BLOCK

! Test 4: a surface in a BLOCK is finalized at its end
BLOCK
  TYPE(GmshPlaneSurface_) :: local
  CALL local%Initiate(outerloop=outer, innerloops=holes, indx=9_I4B)
  CALL OK(local%GetIndx() .EQ. 9, "local surface")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
