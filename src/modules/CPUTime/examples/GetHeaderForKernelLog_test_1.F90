!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Header line for the kernel log file
!
! GetHeaderForKernelLog returns the column names of the comma
! separated lines made by GetStringForKernelLog.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CPUTime_Class, ONLY: CPUTime_
  USE ExceptionHandler_Class, ONLY: e
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(CPUTime_) :: obj
  CHARACTER(:), ALLOCATABLE :: header

  CALL e%SetQuietMode(math%yes)

  ! Test 1: header text
  header = obj%GetHeaderForKernelLog()
  CALL OK(header == &
          "currentTimeStep, currentTime, module, method, time, wallTime", &
          "GetHeaderForKernelLog: header text")

END PROGRAM main
