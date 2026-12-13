!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Check the essential parameters of a Vector_
!
! vec_checkEssentialParam raises an error when `tNodes` or `names` is
! missing or wrong. This test passes a valid parameter list with two
! physical variables, so no error is raised and the program goes on.
! Initiate calls the same check first.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FPL, ONLY: FPL_Finalize
USE FPL, ONLY: FPL_Init
USE FPL, ONLY: ParameterList_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Vector_Class, ONLY: Vector_
USE Vector_Class, ONLY: vec_checkEssentialParam
IMPLICIT NONE

TYPE(Vector_) :: obj
TYPE(ParameterList_) :: param
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)
CALL FPL_Init()
CALL param%Initiate()
ierr = param%Set(key="tNodes", VALUE=[3_I4B, 2_I4B])
ierr = param%Set(key="names", VALUE="U, P")

! Test 1: a valid list passes the check
BLOCK
  CALL vec_checkEssentialParam(obj, param)
  CALL OK(.TRUE., "CheckEssentialParam: valid param accepted")
END BLOCK

! Test 2: Initiate uses the same list; tSize is the sum of tNodes
BLOCK
  CALL obj%Initiate(param)
  CALL OK(obj%tSize .EQ. 5, "CheckEssentialParam: tSize = 3 + 2")
END BLOCK

CALL obj%DEALLOCATE()
CALL param%DEALLOCATE()
CALL FPL_Finalize()
END PROGRAM main
