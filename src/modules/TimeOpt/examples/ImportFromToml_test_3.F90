!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing ImportFromToml (toml table) of TimeOpt class
!
! An empty table gives the default values. A second import on an
! initiated object does nothing; Deallocate allows a new import.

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

CALL e%SetQuietMode(math%yes)

! Test 1: empty table gives default values
BLOCK
  TYPE(toml_table) :: table

  CALL obj%ImportFromToml(table=table)
  CALL OK(obj%IsInitiated(), "empty table: isInit")
  CALL OK(obj%timeDependency .EQ. TypeTimeOpt%timeDependency, &
          "empty table: timeDependency")
  CALL OK(obj%GetTotalTimeSteps() .EQ. TypeTimeOpt%totalTimeSteps, &
          "empty table: totalTimeSteps")
  CALL OK(ABS(obj%GetTimeStepSize() - TypeTimeOpt%dt) .LT. tol, &
          "empty table: dt")
END BLOCK

! Test 2: second import on an initiated object does nothing
BLOCK
  TYPE(toml_table) :: table

  CALL set_value(table, "totalTimeSteps", 7_I4B)
  CALL obj%ImportFromToml(table=table)
  CALL OK(obj%GetTotalTimeSteps() .EQ. TypeTimeOpt%totalTimeSteps, &
          "second import is ignored")
END BLOCK

! Test 3: import after Deallocate reads the table
BLOCK
  TYPE(toml_table) :: table

  CALL obj%DEALLOCATE()
  CALL set_value(table, "totalTimeSteps", 7_I4B)
  CALL obj%ImportFromToml(table=table)
  CALL OK(obj%GetTotalTimeSteps() .EQ. 7, "import after Deallocate")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
