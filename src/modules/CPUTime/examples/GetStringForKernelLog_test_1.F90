!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: One line of the kernel log file
!
! GetStringForKernelLog returns a comma separated line:
! time step, current time, "module", "method", CPU time.
! With OpenMP, the wall time is added as the last column.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CPUTime_Class, ONLY: CPUTime_
  USE ExceptionHandler_Class, ONLY: e
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(CPUTime_) :: obj
  CHARACTER(:), ALLOCATABLE :: line

  CALL e%SetQuietMode(math%yes)

  CALL obj%SetStartTime()
  CALL obj%SetEndTime()

  line = obj%GetStringForKernelLog(currentTimeStep=3, &
                                   currentTime=0.5_DFP, &
                                   methodName="Solve", &
                                   moduleName="Kernel")

  ! Test 1: first column is the time step
  BLOCK
    CALL OK(line(1:2) == "3,", "GetStringForKernelLog: time step")
  END BLOCK

  ! Test 2: module and method names are quoted, module first
  BLOCK
    CALL OK(INDEX(line, ',"Kernel","Solve",') .GT. 0, &
            "GetStringForKernelLog: module and method")
  END BLOCK

  ! Test 3: at least five columns
  BLOCK
    INTEGER(I4B) :: ii
    CALL OK(COUNT([(line(ii:ii) == ",", ii=1, LEN(line))]) .GE. 4, &
            "GetStringForKernelLog: number of columns")
  END BLOCK

END PROGRAM main
