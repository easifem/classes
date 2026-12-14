!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a Vector_ with RealVector and RealVector_Pointer
!
! RealVector(param) returns an initiated Vector_ (vec_Constructor1).
! RealVector_Pointer(param) returns a pointer to a new initiated
! Vector_ (vec_Constructor_1). The caller deallocates the pointer.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FPL, ONLY: FPL_Finalize
USE FPL, ONLY: FPL_Init
USE FPL, ONLY: ParameterList_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Vector_Class, ONLY: RealVector
USE Vector_Class, ONLY: RealVector_Pointer
USE Vector_Class, ONLY: Vector_
IMPLICIT NONE

TYPE(ParameterList_) :: param
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)
CALL FPL_Init()
CALL param%Initiate()
ierr = param%Set(key="tNodes", VALUE=[5_I4B])
ierr = param%Set(key="names", VALUE="U")

! Test 1: RealVector returns an initiated object
BLOCK
  TYPE(Vector_) :: obj
  obj = RealVector(param)
  CALL OK(obj%isInitiated, "RealVector: isInitiated")
  CALL OK(obj%tSize .EQ. 5, "RealVector: tSize = 5")
  CALL OK(ALL(obj%Get() .EQ. 0.0_DFP), "RealVector: values are zero")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: RealVector_Pointer returns an associated, initiated object
BLOCK
  CLASS(Vector_), POINTER :: ptr
  ptr => RealVector_Pointer(param)
  CALL OK(ASSOCIATED(ptr), "RealVector_Pointer: associated")
  CALL OK(ptr%isInitiated, "RealVector_Pointer: isInitiated")
  CALL OK(ptr%tSize .EQ. 5, "RealVector_Pointer: tSize = 5")
  CALL ptr%DEALLOCATE()
  DEALLOCATE (ptr)
END BLOCK

CALL param%DEALLOCATE()
CALL FPL_Finalize()
END PROGRAM main
