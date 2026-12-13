!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a Vector_
!
! The tests check that Deallocate resets isInitiated and tSize, both
! through the type-bound call and through the generic DEALLOCATE,
! and that the object can be initiated again afterwards.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FPL, ONLY: FPL_Finalize
USE FPL, ONLY: FPL_Init
USE FPL, ONLY: ParameterList_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Vector_Class, ONLY: DEALLOCATE
USE Vector_Class, ONLY: Vector_
IMPLICIT NONE

TYPE(Vector_) :: obj
TYPE(ParameterList_) :: param
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)
CALL FPL_Init()
CALL param%Initiate()
ierr = param%Set(key="tNodes", VALUE=[4_I4B])
ierr = param%Set(key="names", VALUE="U")

! Test 1: type-bound Deallocate
BLOCK
  CALL obj%Initiate(param)
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isInitiated, "Deallocate: isInitiated = F")
  CALL OK(obj%tSize .EQ. 0, "Deallocate: tSize = 0")
END BLOCK

! Test 2: generic DEALLOCATE, then initiate again
BLOCK
  CALL obj%Initiate(param)
  CALL DEALLOCATE(obj)
  CALL OK(.NOT. obj%isInitiated, "DEALLOCATE(obj): isInitiated = F")
  CALL obj%Initiate(param)
  CALL OK(obj%tSize .EQ. 4, "Deallocate: initiate again, tSize = 4")
END BLOCK

CALL obj%DEALLOCATE()
CALL param%DEALLOCATE()
CALL FPL_Finalize()
END PROGRAM main
