!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Deallocate method of IterationData class
!
! Import an IterationData_ with storeHistory = true, so that the history
! arrays are allocated, then deallocate it.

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

CALL e%SetQuietMode(math%yes)

CALL set_value(table, "name", "Picard")
CALL set_value(table, "storeHistory", math%yes)
CALL set_value(table, "maxIter", 10_I4B)
CALL set_value(table, "convergenceType", "relative")
CALL set_value(table, "convergenceIn", "residual")
CALL set_value(table, "normType", "L2")
CALL obj%ImportFromToml(table=table)
CALL obj%SetResidualError(2.0_DFP)

CALL obj%DEALLOCATE()

! Test 1: Deallocate resets the status flags
BLOCK
  CALL OK(.NOT. obj%isInit, "Deallocate: isInit is false")
  CALL OK(.NOT. obj%converged, "Deallocate: converged is false")
  CALL OK(.NOT. obj%storeHistory, "Deallocate: storeHistory is false")
END BLOCK

! Test 2: Deallocate frees the history arrays
BLOCK
  CALL OK(.NOT. ALLOCATED(obj%residualHistory), &
          "Deallocate: residualHistory is not allocated")
  CALL OK(.NOT. ALLOCATED(obj%solutionHistory), &
          "Deallocate: solutionHistory is not allocated")
END BLOCK

! Test 3: Deallocate resets the errors
BLOCK
  CALL OK(obj%iterationNumber .EQ. 0, "Deallocate: iterationNumber")
  CALL OK(obj%residualError .EQ. 0.0_DFP, "Deallocate: residualError")
  CALL OK(obj%solutionError .EQ. 0.0_DFP, "Deallocate: solutionError")
END BLOCK

END PROGRAM main
