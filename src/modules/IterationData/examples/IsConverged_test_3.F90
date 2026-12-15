!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing IsConverged method of IterationData class (read-only obj)
!
! Call IsConverged on an INTENT(IN) argument.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeConvergenceOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(convergenceIn=TypeConvergenceOpt%res, &
                  convergenceType=TypeConvergenceOpt%absolute, &
                  residualAbsTolerance=1.0E-4_DFP, &
                  residualError=5.0E-5_DFP)

! Test 1: IsConverged works on a read-only object, criterion holds
BLOCK
  CALL CheckReadOnly(obj, math%yes, "IsConverged: INTENT(IN), true")
END BLOCK

! Test 2: IsConverged works on a read-only object, criterion fails
BLOCK
  CALL obj%SetResidualError(5.0E-4_DFP)
  CALL CheckReadOnly(obj, math%no, "IsConverged: INTENT(IN), false")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

SUBROUTINE CheckReadOnly(it, expected, msg)
  TYPE(IterationData_), INTENT(IN) :: it
  !! read-only iteration data
  LOGICAL(LGT), INTENT(IN) :: expected
  !! expected result of IsConverged
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the check

  CALL OK(it%IsConverged() .EQV. expected, msg)
END SUBROUTINE CheckReadOnly
END PROGRAM main
