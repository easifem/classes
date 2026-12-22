!> author: Shion Shimizu
! date: 2026-12-22
! summary: A toml table without filename gives the default file name
!
! The table [nofilename] of GmshStructuredMesh2.toml has no key
! filename. ImportFromToml reads it without an error, and the file
! name is the default GmshStructuredMesh2.msh.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshStructuredMesh2.toml"
TYPE(GmshStructuredMesh2_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)

! Test 1: the missing filename is not an error and gets the default
CALL obj%ImportFromToml(tomlName="nofilename", filename=filename)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "no error")
CALL OK(obj%filename%chars() .EQ. "GmshStructuredMesh2.msh", &
        "default filename")
CALL OK(ALL(obj%tPoints .EQ. [2, 2]), "tPoints")

CALL e%SetStopOnError(math%yes)

END PROGRAM main
