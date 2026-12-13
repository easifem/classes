!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing ImportFromToml (toml file) of TimeOpt class
!
! Reads the [timeOpt] table of ImportFromToml_test_2.toml.
! startTime, dt and totalTimeSteps are given; endTime is computed.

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

CALL obj%ImportFromToml(tomlName="timeOpt", &
                        filename="./ImportFromToml_test_2.toml")

! Test 1: object is initiated
BLOCK
  CALL OK(obj%IsInitiated(), "ImportFromToml sets isInit")
END BLOCK

! Test 2: time dependency name is converted
BLOCK
  CALL OK(obj%timeDependency .EQ. TypeTimeOpt%pseudostatic, &
          "ImportFromToml timeDependency")
  CALL OK(obj%ToString() .EQ. "PSEUDOSTATIC", &
          "ImportFromToml ToString")
END BLOCK

! Test 3: values read from the file
BLOCK
  CALL OK(obj%GetTotalTimeSteps() .EQ. 5, "ImportFromToml totalTimeSteps")
  CALL OK(ABS(obj%GetTimeStepSize() - 0.2_DFP) .LT. tol, &
          "ImportFromToml dt")
  CALL OK(ABS(obj%GetStartTime() - 0.5_DFP) .LT. tol, &
          "ImportFromToml startTime")
END BLOCK

! Test 4: endTime = startTime + dt * totalTimeSteps
BLOCK
  CALL OK(ABS(obj%GetEndTime() - 1.5_DFP) .LT. tol, &
          "ImportFromToml computes endTime")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
