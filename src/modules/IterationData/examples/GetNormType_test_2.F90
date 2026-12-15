!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing GetNormType method of IterationData class (read-only obj)
!
! Call GetNormType on an INTENT(IN) argument.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: NormL1
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: GetNormType works on a read-only object
BLOCK
  CALL obj%Initiate(normType=NormL1)
  CALL CheckReadOnly(obj)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

SUBROUTINE CheckReadOnly(it)
  TYPE(IterationData_), INTENT(IN) :: it
  !! read-only iteration data

  CALL OK(it%GetNormType() .EQ. NormL1, "GetNormType: INTENT(IN) object")
END SUBROUTINE CheckReadOnly
END PROGRAM main
