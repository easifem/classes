!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing ImportFromToml method of IterationData class (table)
!
! Build a toml table in the program and import the iteration data from
! it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeConvergenceOpt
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

CALL set_value(table, "name", "Newton")
CALL set_value(table, "maxIter", 30_I4B)
CALL set_value(table, "residualRelativeTolerance", 1.0E-6_DFP)
CALL set_value(table, "residualAbsoluteTolerance", 1.0E-8_DFP)
CALL set_value(table, "solutionRelativeTolerance", 1.0E-4_DFP)
CALL set_value(table, "solutionAbsoluteTolerance", 1.0E-3_DFP)
CALL set_value(table, "convergenceType", "both")
CALL set_value(table, "convergenceIn", "solution")
CALL set_value(table, "normType", "Infinity")

CALL obj%ImportFromToml(table=table)

! Test 1: name, status and maxIter
BLOCK
  CALL OK(obj%isInit, "ImportFromToml: isInit is true")
  CALL OK(obj%name .EQ. "Newton", "ImportFromToml: name")
  CALL OK(obj%maxIter .EQ. 30, "ImportFromToml: maxIter")
  CALL OK(.NOT. obj%storeHistory, "ImportFromToml: default storeHistory")
  CALL OK(.NOT. ALLOCATED(obj%residualHistory), &
          "ImportFromToml: no residualHistory")
END BLOCK

! Test 2: tolerances
BLOCK
  CALL OK(ABS(obj%residualRelTolerance - 1.0E-6_DFP) .LT. tol, &
          "ImportFromToml: residualRelTolerance")
  CALL OK(ABS(obj%residualAbsTolerance - 1.0E-8_DFP) .LT. tol, &
          "ImportFromToml: residualAbsTolerance")
  CALL OK(ABS(obj%solutionRelTolerance - 1.0E-4_DFP) .LT. tol, &
          "ImportFromToml: solutionRelTolerance")
  CALL OK(ABS(obj%solutionAbsTolerance - 1.0E-3_DFP) .LT. tol, &
          "ImportFromToml: solutionAbsTolerance")
END BLOCK

! Test 3: convergence options
BLOCK
  CALL OK(obj%convergenceType .EQ. TypeConvergenceOpt%both, &
          "ImportFromToml: convergenceType")
  CALL OK(obj%convergenceIn .EQ. TypeConvergenceOpt%sol, &
          "ImportFromToml: convergenceIn")
  CALL OK(obj%GetNormType() .EQ. TypeConvergenceOpt%normInfinity, &
          "ImportFromToml: normType")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
