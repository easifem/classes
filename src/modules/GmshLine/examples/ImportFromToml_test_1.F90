!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import one Gmsh line from a toml file
!
! The file toml/GmshLine_test.toml has the tables:
!
!- [line]: point = [3, 8] and id = 5,
!- [noid]: only point; id gets the default 0.
!
! The key `point` must hold exactly two point tags.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GmshLine_Class, ONLY: GmshLine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/GmshLine_test.toml"
TYPE(GmshLine_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: point and id are read
BLOCK
  CALL obj%ImportFromToml(tomlName="line", filename=filename)
  CALL OK(ALL(obj%GetPointId() .EQ. [3, 8]), "line: pointId")
  CALL OK(obj%GetIndx() .EQ. 5, "line: id")
END BLOCK

! Test 2: a missing id gives 0
BLOCK
  CALL obj%ImportFromToml(tomlName="noid", filename=filename)
  CALL OK(ALL(obj%GetPointId() .EQ. [1, 2]), "noid: pointId")
  CALL OK(obj%GetIndx() .EQ. 0, "noid: id default")
END BLOCK

END PROGRAM main
