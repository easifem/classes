!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetResidualError0 method of IterationData class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate(residualError0=1.0_DFP)

! Test 1: SetResidualError0 overwrites the initial residual error
BLOCK
  CALL obj%SetResidualError0(3.5_DFP)
  CALL OK(ABS(obj%residualError0 - 3.5_DFP) .LT. 1.0E-12_DFP, &
          "SetResidualError0: value stored")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
