!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing ImportFromToml method of IterationData class (defaults)
!
! Import the iteration data from toml tables with missing keys. A
! missing key gets the default value of the type, which is stored in the
! parameter TypeIterationData.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeConvergenceOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE IterationData_Class, ONLY: IterationData_
USE IterationData_Class, ONLY: TypeIterationData
USE Test_Method, ONLY: OK
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

TYPE(IterationData_) :: obj
TYPE(toml_table) :: table, normTable

CALL e%SetQuietMode(math%yes)

CALL set_value(table, "name", "Picard")
CALL set_value(table, "maxIter", 10_I4B)
CALL set_value(normTable, "normType", "L1")

! Test 1: missing convergence keys get the default codes
BLOCK
  CALL obj%ImportFromToml(table=table)
  CALL OK(obj%name .EQ. "Picard", "ImportFromToml: name")
  CALL OK(obj%maxIter .EQ. 10, "ImportFromToml: maxIter")
  CALL OK(obj%convergenceType .EQ. TypeConvergenceOpt%relative, &
          "ImportFromToml: default convergenceType")
  CALL OK(obj%convergenceIn .EQ. TypeConvergenceOpt%res, &
          "ImportFromToml: default convergenceIn")
  CALL OK(obj%normType .EQ. TypeConvergenceOpt%normL2, &
          "ImportFromToml: default normType")
END BLOCK

! Test 2: name and maxIter are optional
BLOCK
  CALL obj%ImportFromToml(table=normTable)
  CALL OK(obj%normType .EQ. TypeConvergenceOpt%normL1, &
          "ImportFromToml: normType")
  CALL OK(obj%isInit, "ImportFromToml: isInit is true")
  CALL OK(obj%name .EQ. "", "ImportFromToml: default name")
  CALL OK(obj%maxIter .EQ. TypeIterationData%maxIter, &
          "ImportFromToml: default maxIter")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
