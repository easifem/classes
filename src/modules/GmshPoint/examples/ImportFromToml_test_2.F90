!> author: Shion Shimizu
! date: 2026-12-22
! summary: ImportFromToml prints the table when printToml is true
!
! With printToml = yes, ImportFromToml(tomlName, filename) prints the
! table [point] of toml/GmshPoint_test.toml to the screen
! ("toml config = point" and its keys) before it reads the point.
! With printToml = no it prints nothing. In both cases the point is
! read as without printToml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GmshPoint_Class, ONLY: GmshPoint_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/GmshPoint_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(GmshPoint_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = yes prints the table and reads the point
CALL obj%ImportFromToml(tomlName="point", filename=filename, &
                        printToml=math%yes)
CALL OK(ABS(obj%GetX() - 1.5_DFP) .LT. tol, "print yes: x")
CALL OK(ABS(obj%GetMeshSize() - 0.1_DFP) .LT. tol, "print yes: meshSize")
CALL OK(obj%GetIndx() .EQ. 7, "print yes: id")

! Test 2: printToml = no reads the point without printing
CALL obj%ImportFromToml(tomlName="partial", filename=filename, &
                        printToml=math%no)
CALL OK(ABS(obj%GetX() - 3.0_DFP) .LT. tol, "print no: x")
CALL OK(obj%GetIndx() .EQ. 0, "print no: id default")

END PROGRAM main
