!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the outer loop of a plane surface
!
! SetOuterloop copies a curve loop into the surface. GetOuterloop
! returns a copy of the outer loop. Calling SetOuterloop again
! replaces the outer loop.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurface_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshPlaneSurface_) :: obj
TYPE(GmshCurveLoop_) :: loop1, loop2, ans

CALL e%SetQuietMode(math%yes)

CALL loop1%Initiate(curveId=[1, 2, 3, 4], indx=1_I4B, reorient=.FALSE.)
CALL loop2%Initiate(curveId=[5, 6, 7], indx=2_I4B, reorient=.TRUE.)

! Test 1: set the outer loop
CALL obj%SetOuterloop(loop1)
ans = obj%GetOuterloop()
CALL OK(ans%GetIndx() .EQ. 1_I4B, "outer loop tag is 1")
CALL OK(ALL(ans%GetCurveId() .EQ. [1, 2, 3, 4]), "curves 1 to 4")

! Test 2: a second call replaces the outer loop
CALL obj%SetOuterloop(loop2)
ans = obj%GetOuterloop()
CALL OK(ans%GetIndx() .EQ. 2_I4B, "outer loop tag is 2")
CALL OK(SIZE(ans%GetCurveId()) .EQ. 3_I4B, "three curves")
CALL OK(ALL(ans%GetCurveId() .EQ. [5, 6, 7]), "curves 5 to 7")

! Test 3: the surface holds a copy of the loop
CALL loop2%SetIndx(8_I4B)
ans = obj%GetOuterloop()
CALL OK(ans%GetIndx() .EQ. 2_I4B, "copy is not changed")

END PROGRAM main
