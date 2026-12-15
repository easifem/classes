!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: SetResidualError raises an error for a bad history index
!
! An IterationData_ with storeHistory = true and maxIter = 5 has a
! residualHistory with bounds 0:5. The program does not stop on errors,
! so it can count them.
!
! The tests check, in a debug build, that SetResidualError raises one
! error if iterationNumber is out of these bounds, or if the history is
! not allocated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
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
CALL e%SetStopOnError(math%no)

CALL set_value(table, "name", "Picard")
CALL set_value(table, "storeHistory", math%yes)
CALL set_value(table, "maxIter", 5_I4B)
CALL obj%ImportFromToml(table=table)

! Test 1: the last iteration is in bounds
BLOCK
  CALL e%InitCounter()
  CALL obj%SetIterationNumber(5_I4B)
  CALL obj%SetResidualError(0.5_DFP)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 0, &
          "SetResidualError: iterationNumber = maxIter")
  CALL OK(ABS(obj%residualHistory(5) - 0.5_DFP) .LT. tol, &
          "SetResidualError: history at iteration 5")
END BLOCK

! Test 2: iterationNumber above maxIter
BLOCK
  CALL e%InitCounter()
  CALL obj%SetIterationNumber(6_I4B)
  CALL obj%SetResidualError(1.0_DFP)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, &
          "SetResidualError: iterationNumber > maxIter")
END BLOCK

! Test 3: negative iterationNumber
BLOCK
  CALL e%InitCounter()
  CALL obj%SetIterationNumber(-1_I4B)
  CALL obj%SetResidualError(1.0_DFP)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, &
          "SetResidualError: iterationNumber < 0")
END BLOCK

! Test 4: storeHistory is true, but the history is not allocated
BLOCK
  CALL obj%Initiate()
  obj%storeHistory = math%yes
  CALL e%InitCounter()
  CALL obj%SetResidualError(1.0_DFP)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, &
          "SetResidualError: history not allocated")
END BLOCK

CALL e%SetStopOnError(math%yes)
CALL obj%DEALLOCATE()
END PROGRAM main
