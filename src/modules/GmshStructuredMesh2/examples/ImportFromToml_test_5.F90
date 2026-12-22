!> author: Shion Shimizu
! date: 2026-12-22
! summary: ImportFromToml prints the table when printToml is true
!
! With printToml = yes, ImportFromToml(tomlName, filename) prints the
! table [minimal] of GmshStructuredMesh2.toml to the screen ("toml
! config = minimal") before it imports the object. The import itself
! is the same as without printToml; see ImportFromToml_test_2.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshStructuredMesh2.toml"
TYPE(GmshStructuredMesh2_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = yes prints the table and imports the object
BLOCK
  CALL obj%ImportFromToml(tomlName="minimal", filename=filename, &
                          printToml=math%yes)
  CALL OK(obj%filename%chars() .EQ. "minimal.msh", "print yes: filename")
  CALL OK(ALL(obj%tPoints .EQ. [2, 2]), "print yes: tPoints")
  CALL OK(ALL(obj%edge_tfp .EQ. [4, 4, 6, 6]), "print yes: edge_tfp")
END BLOCK

! Test 2: printToml = no imports the same object
BLOCK
  CALL obj%ImportFromToml(tomlName="minimal", filename=filename, &
                          printToml=math%no)
  CALL OK(obj%filename%chars() .EQ. "minimal.msh", "print no: filename")
  CALL OK(ALL(obj%edge_tfp .EQ. [4, 4, 6, 6]), "print no: edge_tfp")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
