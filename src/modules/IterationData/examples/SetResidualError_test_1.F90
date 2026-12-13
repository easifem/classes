!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetResidualError method of IterationData class
!
! Set the residual error without and with storeHistory. With
! storeHistory the value is also stored in residualHistory at the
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
  CALL obj%Initiate(residualError=1.0_DFP)
  CALL obj%SetResidualError(0.25_DFP)
  CALL OK(ABS(obj%residualError - 0.25_DFP) .LT. tol, &
          "SetResidualError: value stored")
  CALL OK(.NOT. ALLOCATED(obj%residualHistory), &
          "SetResidualError: no history")
END BLOCK

! Test 2: with history
BLOCK
  TYPE(toml_table) :: table

  CALL set_value(table, "name", "Picard")
  CALL set_value(table, "storeHistory", math%yes)
  CALL set_value(table, "maxIter", 5_I4B)
  CALL set_value(table, "convergenceType", "relative")
  CALL set_value(table, "convergenceIn", "residual")
  CALL set_value(table, "normType", "L2")
  CALL obj%ImportFromToml(table=table)

  CALL obj%SetIterationNumber(0_I4B)
  CALL obj%SetResidualError(1.0_DFP)
  CALL obj%SetIterationNumber(1_I4B)
  CALL obj%SetResidualError(0.5_DFP)

  CALL OK(ABS(obj%residualError - 0.5_DFP) .LT. tol, &
          "SetResidualError: last value stored")
  CALL OK(ABS(obj%residualHistory(0) - 1.0_DFP) .LT. tol, &
          "SetResidualError: history at iteration 0")
  CALL OK(ABS(obj%residualHistory(1) - 0.5_DFP) .LT. tol, &
          "SetResidualError: history at iteration 1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
