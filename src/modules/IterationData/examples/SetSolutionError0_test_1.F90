!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetSolutionError0 method of IterationData class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate(solutionError0=1.0_DFP)

! Test 1: SetSolutionError0 overwrites the initial solution error
BLOCK
  CALL obj%SetSolutionError0(4.25_DFP)
  CALL OK(ABS(obj%solutionError0 - 4.25_DFP) .LT. 1.0E-12_DFP, &
          "SetSolutionError0: value stored")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
