!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing ImportFromToml method of IterationData class (file)
!
! Import the iteration data from the [IterationData] table of the file
! iterationdata_example.toml. The file sets storeHistory = true, so the
! history arrays are allocated with bounds 0:maxIter.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeConvergenceOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%ImportFromToml(tomlName="IterationData", &
                        filename="iterationdata_example.toml")

! Test 1: scalar data
BLOCK
  CALL OK(obj%isInit, "ImportFromToml: isInit is true")
  CALL OK(obj%name .EQ. "Picard", "ImportFromToml: name")
  CALL OK(obj%GetMaxIter() .EQ. 20, "ImportFromToml: maxIter")
  CALL OK(ABS(obj%residualAbsTolerance - 1.0E-6_DFP) .LT. tol, &
          "ImportFromToml: residualAbsTolerance")
  CALL OK(obj%convergenceType .EQ. TypeConvergenceOpt%relative, &
          "ImportFromToml: convergenceType")
  CALL OK(obj%convergenceIn .EQ. TypeConvergenceOpt%res, &
          "ImportFromToml: convergenceIn")
  CALL OK(obj%GetNormType() .EQ. TypeConvergenceOpt%normL2, &
          "ImportFromToml: normType")
END BLOCK

! Test 2: history arrays
BLOCK
  CALL OK(obj%storeHistory, "ImportFromToml: storeHistory")
  CALL OK(ALLOCATED(obj%residualHistory), &
          "ImportFromToml: residualHistory allocated")
  CALL OK(LBOUND(obj%residualHistory, 1) .EQ. 0 .AND. &
          UBOUND(obj%residualHistory, 1) .EQ. 20, &
          "ImportFromToml: residualHistory bounds")
  CALL OK(ALLOCATED(obj%solutionHistory), &
          "ImportFromToml: solutionHistory allocated")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
