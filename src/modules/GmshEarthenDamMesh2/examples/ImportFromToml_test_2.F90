!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import an earthen dam model from a TOML table
!
! ImportFromToml(table) reads the model from a TOML table that the
! caller already has. Here the table comes from GetValue of
! TomlUtility, and the node is the table [dam] of
! GmshEarthenDamMesh2.toml (4 points, 4 lines, 1 plane surface and
! 3 physical groups).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshEarthenDamMesh2_Class, ONLY: GmshEarthenDamMesh2_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshEarthenDamMesh2.toml"
TYPE(GmshEarthenDamMesh2_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename=filename)
node => NULL()
CALL toml_get(table, "dam", node)
CALL OK(ASSOCIATED(node), "table dam found")

CALL obj%ImportFromToml(table=node)

! Test 1: the scalar keys and the number of entities
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  txt = DisplayText(obj)
  CALL OK(INDEX(txt, "recombineAll: TRUE") .GT. 0, &
          "recombineAll is true")
  CALL OK(INDEX(txt, "EarthenDamMesh2_test.msh") .GT. 0, &
          "filename is read")
  CALL OK(INDEX(txt, "points(4) ASSOCIATED : TRUE") .GT. 0, &
          "4 points")
  CALL OK(INDEX(txt, "lines(4) ASSOCIATED : TRUE") .GT. 0, "4 lines")
  CALL OK(INDEX(txt, "surfaces(1) ASSOCIATED : TRUE") .GT. 0, &
          "1 surface")
  CALL OK(INDEX(txt, "physicalGroups(3) ASSOCIATED : TRUE") .GT. 0, &
          "3 physical groups")
END BLOCK

CALL obj%DEALLOCATE()
node => NULL()
DEALLOCATE (table)

CONTAINS

! Write obj with Display to a scratch file and return all its lines
FUNCTION DisplayText(dam) RESULT(ans)
  TYPE(GmshEarthenDamMesh2_), INTENT(INOUT) :: dam
  CHARACTER(:), ALLOCATABLE :: ans

  INTEGER(I4B) :: unitno, ios
  CHARACTER(512) :: line, iomsg

  ans = ""
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL dam%Display(msg="dam:", unitno=unitno)
  REWIND (unitno)
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    ans = ans//" "//TRIM(ADJUSTL(line))
  END DO readloop
  CLOSE (unitno)
END FUNCTION DisplayText

END PROGRAM main
