!> author: Shion Shimizu
! date: 2026-12-22
! summary: ImportFromToml prints the table when printToml is true
!
! With printToml = yes, ImportFromToml(tomlName, filename) prints the
! table [surface] of GmshPlaneSurface.toml to the screen ("toml config
! = surface", its id and the table [outerloop]) before it reads the
! surface. With printToml = no it prints nothing. In both cases the
! surface is read as without printToml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurface_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshPlaneSurface.toml"
TYPE(GmshPlaneSurface_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = yes prints the table and reads the surface
CALL obj%ImportFromToml(tomlName="surface", filename=filename, &
                        printToml=math%yes)
CALL OK(obj%GetIndx() .EQ. 3, "print yes: surface tag")

! Test 2: printToml = no reads the surface without printing
CALL obj%ImportFromToml(tomlName="surface", filename=filename, &
                        printToml=math%no)
CALL OK(obj%GetIndx() .EQ. 3, "print no: surface tag")

END PROGRAM main
