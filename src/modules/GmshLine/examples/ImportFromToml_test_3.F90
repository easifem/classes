!> author: Shion Shimizu
! date: 2026-12-22
! summary: ImportFromToml prints the table when printToml is true
!
! With printToml = yes, ImportFromToml(tomlName, filename) prints the
! table [line] of toml/GmshLine_test.toml to the screen
! ("toml config = line" and its keys) before it reads the line.
! With printToml = no it prints nothing. In both cases the line is
! read as without printToml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GmshLine_Class, ONLY: GmshLine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/GmshLine_test.toml"
TYPE(GmshLine_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = yes prints the table and reads the line
CALL obj%ImportFromToml(tomlName="line", filename=filename, &
                        printToml=math%yes)
CALL OK(ALL(obj%GetPointId() .EQ. [3, 8]), "print yes: pointId")
CALL OK(obj%GetIndx() .EQ. 5, "print yes: id")

! Test 2: printToml = no reads the line without printing
CALL obj%ImportFromToml(tomlName="noid", filename=filename, &
                        printToml=math%no)
CALL OK(ALL(obj%GetPointId() .EQ. [1, 2]), "print no: pointId")
CALL OK(obj%GetIndx() .EQ. 0, "print no: id default")

END PROGRAM main
