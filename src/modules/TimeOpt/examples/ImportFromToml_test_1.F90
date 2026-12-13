!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing ImportFromToml (toml table) of TimeOpt class
!
! startTime, endTime and totalTimeSteps are given; dt is computed.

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

CALL set_value(table, "timeDependency", "Dynamic")
CALL set_value(table, "totalTimeSteps", 4_I4B)
CALL set_value(table, "startTime", 1.0_DFP)
CALL set_value(table, "endTime", 3.0_DFP)

CALL obj%ImportFromToml(table=table)

! Test 1: object is initiated
BLOCK
  CALL OK(obj%IsInitiated(), "ImportFromToml sets isInit")
END BLOCK

! Test 2: time dependency name is converted
BLOCK
  CALL OK(obj%timeDependency .EQ. TypeTimeOpt%dynamic, &
          "ImportFromToml timeDependency")
END BLOCK

! Test 3: values read from the table
BLOCK
  CALL OK(obj%GetTotalTimeSteps() .EQ. 4, "ImportFromToml totalTimeSteps")
  CALL OK(ABS(obj%GetStartTime() - 1.0_DFP) .LT. tol, &
          "ImportFromToml startTime")
  CALL OK(ABS(obj%GetEndTime() - 3.0_DFP) .LT. tol, &
          "ImportFromToml endTime")
END BLOCK

! Test 4: dt = (endTime - startTime) / totalTimeSteps
BLOCK
  CALL OK(ABS(obj%GetTimeStepSize() - 0.5_DFP) .LT. tol, &
          "ImportFromToml computes dt")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
