!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Initiate and Deallocate of NativeSerialEngine class
!
! The native serial engine has no state. Initiate and Deallocate do
! nothing, so they can be called in any order and many times.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE NativeSerialEngine_Class, ONLY: NativeSerialEngine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(NativeSerialEngine_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Initiate and Deallocate
BLOCK
  CALL obj%Initiate()
  CALL obj%DEALLOCATE()
  CALL OK(.TRUE., "NativeSerialEngine: Initiate then Deallocate")
END BLOCK

! Test 2: calling Initiate and Deallocate again
BLOCK
  CALL obj%Initiate()
  CALL obj%Initiate()
  CALL obj%DEALLOCATE()
  CALL obj%DEALLOCATE()
  CALL OK(.TRUE., "NativeSerialEngine: repeated calls")
END BLOCK

END PROGRAM main
