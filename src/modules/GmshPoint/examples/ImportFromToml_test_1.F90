!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import one Gmsh point from a toml file
!
! The file toml/GmshPoint_test.toml has the tables:
!
!- [point]: all keys x, y, z, meshSize and id,
!- [partial]: only x; the other keys get the default 0.
!
! ImportFromToml(tomlName, filename) reads the table and calls
! ImportFromToml(table).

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

! Test 1: all keys are read
BLOCK
  CALL obj%ImportFromToml(tomlName="point", filename=filename)
  CALL OK(ABS(obj%GetX() - 1.5_DFP) .LT. tol, "point: x")
  CALL OK(ABS(obj%GetY() + 2.0_DFP) .LT. tol, "point: y")
  CALL OK(ABS(obj%GetZ() - 0.25_DFP) .LT. tol, "point: z")
  CALL OK(ABS(obj%GetMeshSize() - 0.1_DFP) .LT. tol, "point: meshSize")
  CALL OK(obj%GetIndx() .EQ. 7, "point: id")
END BLOCK

! Test 2: missing keys get the default value 0
BLOCK
  CALL obj%ImportFromToml(tomlName="partial", filename=filename)
  CALL OK(ABS(obj%GetX() - 3.0_DFP) .LT. tol, "partial: x")
  CALL OK(ABS(obj%GetY()) .LT. tol, "partial: y default")
  CALL OK(ABS(obj%GetZ()) .LT. tol, "partial: z default")
  CALL OK(ABS(obj%GetMeshSize()) .LT. tol, "partial: meshSize default")
  CALL OK(obj%GetIndx() .EQ. 0, "partial: id default")
END BLOCK

END PROGRAM main
