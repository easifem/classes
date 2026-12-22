!> author: Shion Shimizu
! date: 2026-12-22
! summary: ImportFromToml prints the table when printToml is true
!
! With printToml = yes, ImportFromToml(tomlName, filename) prints the
! table [group] of toml/GmshPhysicalGroup_test.toml to the screen
! ("toml config = group" and its keys) before it reads the group.
! With printToml = no it prints nothing. In both cases the group is
! read as without printToml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroup_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
                           "./toml/GmshPhysicalGroup_test.toml"
TYPE(GmshPhysicalGroup_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = yes prints the table and reads the group
CALL obj%ImportFromToml(tomlName="group", filename=filename, &
                        printToml=math%yes)
CALL OK(obj%GetIndx() .EQ. 3, "print yes: id")
CALL OK(obj%GetName() .EQ. "domain", "print yes: name")

! Test 2: printToml = no reads the group without printing
CALL obj%ImportFromToml(tomlName="unnamed", filename=filename, &
                        printToml=math%no)
CALL OK(obj%GetIndx() .EQ. 4, "print no: id")
CALL OK(ALL(obj%GetTags() .EQ. [5]), "print no: tags")

END PROGRAM main
