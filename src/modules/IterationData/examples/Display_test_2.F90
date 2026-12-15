!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing Display method of IterationData class (read-only obj)
!
! Display an INTENT(IN) argument that holds an error history.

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

CALL obj%Initiate(maxIter=2_I4B, storeHistory=math%yes)
obj%residualHistory = 1.0_DFP
obj%solutionHistory = 2.0_DFP

! Test 1: Display works on a read-only object
BLOCK
  CALL ShowReadOnly(obj)
  CALL OK(math%yes, "Display: INTENT(IN) object")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

SUBROUTINE ShowReadOnly(it)
  TYPE(IterationData_), INTENT(IN) :: it
  !! read-only iteration data

  CALL it%Display("IterationData: ")
END SUBROUTINE ShowReadOnly
END PROGRAM main
