!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetSolutionError method of IterationData class
!
! Set the solution error without and with storeHistory. With
! storeHistory the value is also stored in solutionHistory at the
! present iteration number.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

TYPE(IterationData_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: without history
BLOCK
  CALL obj%Initiate(solutionError=1.0_DFP)
  CALL obj%SetSolutionError(0.125_DFP)
  CALL OK(ABS(obj%solutionError - 0.125_DFP) .LT. tol, &
          "SetSolutionError: value stored")
  CALL OK(.NOT. ALLOCATED(obj%solutionHistory), &
          "SetSolutionError: no history")
END BLOCK

! Test 2: with history
BLOCK
  TYPE(toml_table) :: table

  CALL set_value(table, "name", "Picard")
  CALL set_value(table, "storeHistory", math%yes)
  CALL set_value(table, "maxIter", 5_I4B)
  CALL set_value(table, "convergenceType", "relative")
  CALL set_value(table, "convergenceIn", "solution")
  CALL set_value(table, "normType", "L2")
  CALL obj%ImportFromToml(table=table)

  CALL obj%SetIterationNumber(2_I4B)
  CALL obj%SetSolutionError(0.75_DFP)

  CALL OK(ABS(obj%solutionError - 0.75_DFP) .LT. tol, &
          "SetSolutionError: value stored with history")
  CALL OK(ABS(obj%solutionHistory(2) - 0.75_DFP) .LT. tol, &
          "SetSolutionError: history at iteration 2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
