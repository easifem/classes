!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import one Gmsh physical group from a toml file
!
! The file toml/GmshPhysicalGroup_test.toml has the tables:
!
!- [group]: all keys dim, id, name and tags,
!- [unnamed]: no name; the name gets the default
!  physicalEntities_dim_<dim>_indx_<id>.
!
! ImportFromToml(tomlName, filename) reads the table and calls
! ImportFromToml(table).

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

! Test 1: all keys are read
BLOCK
  CALL obj%ImportFromToml(tomlName="group", filename=filename)
  CALL OK(obj%GetDim() .EQ. 2, "group: dim")
  CALL OK(obj%GetIndx() .EQ. 3, "group: id")
  CALL OK(obj%GetName() .EQ. "domain", "group: name")
  CALL OK(ALL(obj%GetTags() .EQ. [1, 2]), "group: tags")
END BLOCK

! Test 2: a missing name gets the default name
BLOCK
  CALL obj%ImportFromToml(tomlName="unnamed", filename=filename)
  CALL OK(obj%GetDim() .EQ. 1, "unnamed: dim")
  CALL OK(obj%GetIndx() .EQ. 4, "unnamed: id")
  CALL OK(obj%GetName() .EQ. "physicalEntities_dim_1_indx_4", &
          "unnamed: default name")
  CALL OK(ALL(obj%GetTags() .EQ. [5]), "unnamed: tags")
END BLOCK

END PROGRAM main
