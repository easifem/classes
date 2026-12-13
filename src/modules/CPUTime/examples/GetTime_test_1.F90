!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Measure CPU time with SetStartTime, SetEndTime and GetTime
!
! SetStartTime stores the CPU time in t1, SetEndTime stores it in t2.
! GetTime returns t2 - t1.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CPUTime_Class, ONLY: CPUTime_
  USE ExceptionHandler_Class, ONLY: e
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(CPUTime_) :: obj

  CALL e%SetQuietMode(math%yes)

  ! Test 1: elapsed time of a small loop is not negative
  BLOCK
    REAL(DFP) :: s
    INTEGER(I4B) :: ii

    CALL obj%SetStartTime()
    s = 0.0_DFP
    DO ii = 1, 1000000
      s = s + SQRT(REAL(ii, DFP))
    END DO
    CALL obj%SetEndTime()

    CALL OK(s .GT. 0.0_DFP .AND. obj%GetTime() .GE. 0.0_DFP, &
            "GetTime: elapsed time >= 0")
    CALL OK(obj%t2 .GE. obj%t1, "SetEndTime: t2 >= t1")
  END BLOCK

  ! Test 2: GetTime returns t2 - t1
  BLOCK
    obj%t1 = 1.5_DFP
    obj%t2 = 4.0_DFP
    CALL OK(ABS(obj%GetTime() - 2.5_DFP) .LT. 1.0E-12_DFP, &
            "GetTime: t2 - t1")
  END BLOCK

END PROGRAM main
