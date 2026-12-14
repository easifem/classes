!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set one inner loop of a plane surface
!
! SetInnerloop(innerloop, loopId) copies innerloop into inner loop
! number loopId. Call AllocateInnerloops first, so that loopId is at
! most the number of inner loops. GetInnerloopPointer(loopId) returns
! a pointer to the stored copy.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurface_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshPlaneSurface_) :: obj
TYPE(GmshCurveLoop_), TARGET :: hole1, hole2
CLASS(GmshCurveLoop_), POINTER :: ptr

CALL e%SetQuietMode(math%yes)

CALL hole1%Initiate(curveId=[5, 6, 7, 8], indx=2_I4B, reorient=.FALSE.)
CALL hole2%Initiate(curveId=[9, 10, 11], indx=3_I4B, reorient=.FALSE.)

CALL obj%AllocateInnerloops(tsize=2_I4B)

! Test 1: set inner loop 2
CALL obj%SetInnerloop(innerloop=hole2, loopId=2_I4B)
ptr => obj%GetInnerloopPointer(2_I4B)
CALL OK(ASSOCIATED(ptr), "inner loop 2 is set")
CALL OK(ptr%GetIndx() .EQ. 3_I4B, "inner loop 2 has tag 3")

! Test 2: set inner loop 1
CALL obj%SetInnerloop(innerloop=hole1, loopId=1_I4B)
ptr => obj%GetInnerloopPointer(1_I4B)
CALL OK(ALL(ptr%GetCurveId() .EQ. [5, 6, 7, 8]), &
        "inner loop 1 has curves 5 to 8")

! Test 3: setting again overwrites the copy
CALL obj%SetInnerloop(innerloop=hole2, loopId=1_I4B)
ptr => obj%GetInnerloopPointer(1_I4B)
CALL OK(ptr%GetIndx() .EQ. 3_I4B, "inner loop 1 now has tag 3")

ptr => NULL()
END PROGRAM main
