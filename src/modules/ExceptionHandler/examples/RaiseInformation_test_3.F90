!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Raise messages in an OpenMP loop
!
! Several threads raise messages at the same time. The program must not
! crash (easifem/classes#1801). Each thread has its own handler `e`, so the
! flags are set in each thread and the counters are summed.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 20000
CHARACTER(*), PARAMETER :: msg = "My_Class@Methods.F90::obj_Get() - hello"
INTEGER(I4B) :: ii, nInfo, nWarn, nDebug, nError

nInfo = 0
nWarn = 0
nDebug = 0
nError = 0

!$OMP PARALLEL NUM_THREADS(8) REDUCTION(+:nInfo, nWarn, nDebug, nError)
CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

!$OMP DO
DO ii = 1, n
  CALL e%RaiseInformation(msg)
  CALL e%RaiseWarning(msg)
  CALL e%RaiseDebug(msg)
  CALL e%RaiseError(msg)
END DO
!$OMP END DO

nInfo = nInfo + e%GetCounter(EXCEPTION_INFORMATION)
nWarn = nWarn + e%GetCounter(EXCEPTION_WARNING)
nDebug = nDebug + e%GetCounter(EXCEPTION_DEBUG)
nError = nError + e%GetCounter(EXCEPTION_ERROR)
!$OMP END PARALLEL

CALL OK(nInfo .EQ. n, "information counter")
CALL OK(nWarn .EQ. n, "warning counter")
CALL OK(nDebug .EQ. n, "debug counter")
CALL OK(nError .EQ. n, "error counter")
END PROGRAM main
