!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing SetParam method of TimeOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
USE TimeOpt_Class, ONLY: TypeTimeOpt
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(TimeOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: set all parameters
BLOCK
  CALL obj%SetParam(timeDependency=TypeTimeOpt%static, &
                    totalTimeSteps=10, currentTimeStep=3, &
                    currentTime=0.3_DFP, dt=0.1_DFP, &
                    startTime=0.0_DFP, endTime=1.0_DFP)

  CALL OK(obj%timeDependency .EQ. TypeTimeOpt%static, &
          "SetParam timeDependency")
  CALL OK(obj%GetTotalTimeSteps() .EQ. 10, "SetParam totalTimeSteps")
  CALL OK(obj%GetCurrentTimeStep() .EQ. 3, "SetParam currentTimeStep")
  CALL OK(ABS(obj%GetCurrentTime() - 0.3_DFP) .LT. tol, &
          "SetParam currentTime")
  CALL OK(ABS(obj%GetTimeStepSize() - 0.1_DFP) .LT. tol, "SetParam dt")
  CALL OK(ABS(obj%GetStartTime() - 0.0_DFP) .LT. tol, &
          "SetParam startTime")
  CALL OK(ABS(obj%GetEndTime() - 1.0_DFP) .LT. tol, "SetParam endTime")
END BLOCK

! Test 2: absent arguments keep their values
BLOCK
  CALL obj%SetParam(dt=0.5_DFP)

  CALL OK(ABS(obj%GetTimeStepSize() - 0.5_DFP) .LT. tol, &
          "SetParam changes only dt")
  CALL OK(obj%GetTotalTimeSteps() .EQ. 10, &
          "SetParam keeps totalTimeSteps")
  CALL OK(ABS(obj%GetEndTime() - 1.0_DFP) .LT. tol, &
          "SetParam keeps endTime")
END BLOCK

! Test 3: SetParam does not mark the object as initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "SetParam keeps isInit false")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
