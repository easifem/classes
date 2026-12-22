!> author: Shion Shimizu
! date: 2026-12-22
! summary: ImportFromToml prints the table when printToml is true
!
! Input: ImportFromToml_test_1.toml in this directory.
!
! With printToml = yes, ImportFromToml(tomlName, filename) prints the
! table [loop1] to the screen ("toml config = loop1" and its keys)
! before it reads the loop. With printToml = no it prints nothing. In
! both cases the loop is read as without printToml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_1.toml"
TYPE(GmshCurveLoop_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = yes prints the table and reads the loop
CALL obj%ImportFromToml(tomlName="loop1", filename=filename, &
                        printToml=math%yes)
CALL OK(obj%GetIndx() .EQ. 2, "print yes: indx")
CALL OK(ALL(obj%GetCurveId() .EQ. [1, 2, 3, 4]), "print yes: curve ids")

! Test 2: printToml = no reads the loop without printing
CALL obj%ImportFromToml(tomlName="loop2", filename=filename, &
                        printToml=math%no)
CALL OK(obj%GetIndx() .EQ. 0, "print no: default indx")
CALL OK(ALL(obj%GetCurveId() .EQ. [5, -6, 7]), "print no: curve ids")

END PROGRAM main
