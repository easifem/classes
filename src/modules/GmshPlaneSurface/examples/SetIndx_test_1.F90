!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the tag of a plane surface
!
! SetIndx sets the tag of the surface in the Gmsh model, and GetIndx
! returns it. A new surface has the tag 1. The tag 0 asks Gmsh to
! choose a tag in CreateGmshModel.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurface_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshPlaneSurface_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: default tag
CALL OK(obj%GetIndx() .EQ. 1, "default tag is 1")

! Test 2: set a tag
CALL obj%SetIndx(7_I4B)
CALL OK(obj%GetIndx() .EQ. 7, "tag is 7")

! Test 3: tag 0
CALL obj%SetIndx(0_I4B)
CALL OK(obj%GetIndx() .EQ. 0, "tag is 0")

END PROGRAM main
