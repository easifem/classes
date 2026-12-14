!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Header line for the kernel log file
!
! GetHeaderForKernelLog returns the column names of the comma
! separated lines made by GetStringForKernelLog. The column
! wallTime is present only with OpenMP, like in the lines.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CPUTime_Class, ONLY: CPUTime_
  USE ExceptionHandler_Class, ONLY: e
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(CPUTime_) :: obj
  CHARACTER(:), ALLOCATABLE :: header, line
  INTEGER(I4B) :: ii

  CALL e%SetQuietMode(math%yes)

  CALL obj%SetStartTime()
  CALL obj%SetEndTime()

  header = obj%GetHeaderForKernelLog()
  line = obj%GetStringForKernelLog(currentTimeStep=1, &
                                   currentTime=0.1_DFP, &
                                   methodName="Solve", &
                                   moduleName="Kernel")

  ! Test 1: first five column names, no spaces
  CALL OK(INDEX(header, "currentTimeStep,currentTime,module,method,time") &
          .EQ. 1, "GetHeaderForKernelLog: header text")

  ! Test 2: header and line have the same number of columns
  CALL OK(COUNT([(header(ii:ii) == ",", ii=1, LEN(header))]) .EQ. &
          COUNT([(line(ii:ii) == ",", ii=1, LEN(line))]), &
          "GetHeaderForKernelLog: same columns as line")

END PROGRAM main
