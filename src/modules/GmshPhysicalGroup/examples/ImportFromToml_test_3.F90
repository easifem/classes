!> author: Shion Shimizu
! date: 2026-12-22
! summary: A toml table without id gives the id 0
!
! The table [noid] of toml/GmshPhysicalGroup_test.toml has dim and
! tags but no id. ImportFromToml reads it without an error; the id is
! 0, so CreateGmshModel lets Gmsh pick the tag. The name gets the
! default physicalEntities_dim_1_indx_0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroup_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
                           "./toml/GmshPhysicalGroup_test.toml"
TYPE(GmshPhysicalGroup_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)

! Test 1: the missing id is 0 and is not an error
CALL obj%ImportFromToml(tomlName="noid", filename=filename)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "no error")
CALL OK(obj%GetIndx() .EQ. 0, "id is 0")
CALL OK(obj%GetDim() .EQ. 1, "dim")
CALL OK(ALL(obj%GetTags() .EQ. [6]), "tags")
CALL OK(obj%GetName() .EQ. "physicalEntities_dim_1_indx_0", &
        "default name")

CALL e%SetStopOnError(math%yes)

END PROGRAM main
