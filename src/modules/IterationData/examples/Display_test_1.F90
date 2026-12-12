!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Display method of IterationData class
!
! Display an initiated IterationData_ on the screen.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(maxIter=20_I4B, residualError0=1.0_DFP)

! Test 1: Display runs without error
BLOCK
  CALL obj%Display("IterationData: ")
  CALL OK(math%yes, "Display: runs")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
