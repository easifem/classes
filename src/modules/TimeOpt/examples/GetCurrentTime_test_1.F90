!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing GetCurrentTime method of TimeOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(TimeOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: default current time is zero
BLOCK
  CALL OK(ABS(obj%GetCurrentTime()) .LT. tol, "GetCurrentTime default")
END BLOCK

! Test 2: current time set by SetParam
BLOCK
  CALL obj%SetParam(currentTime=2.5_DFP)
  CALL OK(ABS(obj%GetCurrentTime() - 2.5_DFP) .LT. tol, &
          "GetCurrentTime after SetParam")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
