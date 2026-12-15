!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing ImportFromToml method of IterationData class (printToml)
!
! Import the iteration data from the file iterationdata_example.toml and
! print the table on the screen.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: printToml true prints the table and still imports the data
BLOCK
  CALL obj%ImportFromToml(tomlName="IterationData", &
                          filename="iterationdata_example.toml", &
                          printToml=math%yes)
  CALL OK(obj%GetMaxIter() .EQ. 20, "ImportFromToml: printToml true")
END BLOCK

! Test 2: printToml false prints nothing and imports the data
BLOCK
  CALL obj%ImportFromToml(tomlName="IterationData", &
                          filename="iterationdata_example.toml", &
                          printToml=math%no)
  CALL OK(obj%GetMaxIter() .EQ. 20, "ImportFromToml: printToml false")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
