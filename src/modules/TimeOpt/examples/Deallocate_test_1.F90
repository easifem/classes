!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing Deallocate method of TimeOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
USE TimeOpt_Class, ONLY: TypeTimeOpt
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(TimeOpt_) :: obj
TYPE(toml_table) :: table

CALL e%SetQuietMode(math%yes)

CALL set_value(table, "timeDependency", "Static")
CALL set_value(table, "totalTimeSteps", 8_I4B)
CALL set_value(table, "dt", 0.5_DFP)
CALL obj%ImportFromToml(table=table)
CALL obj%SetParam(currentTimeStep=3, currentTime=1.5_DFP, &
                  startTime=0.0_DFP, endTime=4.0_DFP)

! Test 1: Deallocate resets isInit
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "Deallocate resets isInit")
END BLOCK

! Test 2: Deallocate restores the default values
BLOCK
  CALL OK(obj%timeDependency .EQ. TypeTimeOpt%timeDependency, &
          "Deallocate timeDependency")
  CALL OK(obj%GetTotalTimeSteps() .EQ. TypeTimeOpt%totalTimeSteps, &
          "Deallocate totalTimeSteps")
  CALL OK(obj%GetCurrentTimeStep() .EQ. TypeTimeOpt%currentTimeStep, &
          "Deallocate currentTimeStep")
  CALL OK(ABS(obj%GetCurrentTime() - TypeTimeOpt%currentTime) .LT. tol, &
          "Deallocate currentTime")
  CALL OK(ABS(obj%GetTimeStepSize() - TypeTimeOpt%dt) .LT. tol, &
          "Deallocate dt")
  CALL OK(ABS(obj%GetStartTime() - TypeTimeOpt%startTime) .LT. tol, &
          "Deallocate startTime")
  CALL OK(ABS(obj%GetEndTime() - TypeTimeOpt%endTime) .LT. tol, &
          "Deallocate endTime")
END BLOCK

! Test 3: Deallocate on a default object is harmless
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(obj%GetTotalTimeSteps() .EQ. TypeTimeOpt%totalTimeSteps, &
          "Deallocate twice")
END BLOCK
END PROGRAM main
