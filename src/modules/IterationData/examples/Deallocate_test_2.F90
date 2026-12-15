!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing Deallocate method of IterationData class (reuse)
!
! Import an IterationData_ with storeHistory = true, then use the same
! object again. Deallocate resets the name, and Initiate, which calls
! Deallocate, switches the history off, so the errors can be set without
! the history arrays.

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
TYPE(toml_table) :: table
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

CALL set_value(table, "name", "Picard")
CALL set_value(table, "storeHistory", math%yes)
CALL set_value(table, "maxIter", 10_I4B)
CALL set_value(table, "convergenceType", "relative")
CALL set_value(table, "convergenceIn", "residual")
CALL set_value(table, "normType", "L2")

! Test 1: Deallocate resets the name
BLOCK
  CALL obj%ImportFromToml(table=table)
  CALL OK(obj%name .EQ. "Picard", "ImportFromToml: name")
  CALL obj%DEALLOCATE()
  CALL OK(obj%name .EQ. "", "Deallocate: name is empty")
END BLOCK

! Test 2: Initiate after a run with history
BLOCK
  CALL obj%ImportFromToml(table=table)
  CALL OK(obj%storeHistory, "ImportFromToml: storeHistory is true")
  CALL obj%Initiate(maxIter=10_I4B)
  CALL OK(.NOT. obj%storeHistory, "Initiate: storeHistory is false")
  CALL OK(obj%name .EQ. "", "Initiate: name is empty")
END BLOCK

! Test 3: the errors can be set without the history arrays
BLOCK
  CALL obj%SetResidualError(1.0_DFP)
  CALL obj%SetSolutionError(2.0_DFP)
  CALL OK(ABS(obj%residualError - 1.0_DFP) .LT. tol, &
          "SetResidualError: residualError")
  CALL OK(ABS(obj%solutionError - 2.0_DFP) .LT. tol, &
          "SetSolutionError: solutionError")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
