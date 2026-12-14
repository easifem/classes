!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import an earthen dam model from a TOML file
!
! ImportFromToml(tomlName, filename) opens the file, finds the table
! tomlName and reads recombineAll, filename and the arrays point,
! line, planeSurface and physicalGroup from it. The components are
! private, so the test reads them back with Display.
!
! The table [dam] of GmshEarthenDamMesh2.toml has 4 points, 4 lines,
! 1 plane surface and 3 physical groups. The table [empty] has no key.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshEarthenDamMesh2_Class, ONLY: GmshEarthenDamMesh2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshEarthenDamMesh2.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: every key of [dam] is read
BLOCK
  TYPE(GmshEarthenDamMesh2_) :: obj
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%ImportFromToml(tomlName="dam", filename=filename)
  txt = DisplayText(obj)
  CALL OK(INDEX(txt, "recombineAll: TRUE") .GT. 0, &
          "recombineAll is true")
  CALL OK(INDEX(txt, "EarthenDamMesh2_test.msh") .GT. 0, &
          "filename is read")
  CALL OK(INDEX(txt, "points(4) ASSOCIATED : TRUE") .GT. 0, &
          "4 points")
  CALL OK(INDEX(txt, "points(5)") .EQ. 0, "no fifth point")
  CALL OK(INDEX(txt, "lines(4) ASSOCIATED : TRUE") .GT. 0, "4 lines")
  CALL OK(INDEX(txt, "surfaces(1) ASSOCIATED : TRUE") .GT. 0, &
          "1 surface")
  CALL OK(INDEX(txt, "physicalGroups(3) ASSOCIATED : TRUE") .GT. 0, &
          "3 physical groups")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: missing keys get the defaults
BLOCK
  TYPE(GmshEarthenDamMesh2_) :: obj
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%ImportFromToml(tomlName="empty", filename=filename)
  txt = DisplayText(obj)
  CALL OK(INDEX(txt, "recombineAll: FALSE") .GT. 0, &
          "default recombineAll is false")
  CALL OK(INDEX(txt, "EarthenDamMesh2.msh") .GT. 0, &
          "default filename")
  CALL OK(INDEX(txt, "points(1)") .EQ. 0, "no point")
  CALL OK(INDEX(txt, "lines(1)") .EQ. 0, "no line")
  CALL OK(INDEX(txt, "surfaces(1)") .EQ. 0, "no surface")
  CALL OK(INDEX(txt, "physicalGroups(1)") .EQ. 0, "no physical group")
END BLOCK

CONTAINS

! Write obj with Display to a scratch file and return all its lines
FUNCTION DisplayText(obj) RESULT(ans)
  TYPE(GmshEarthenDamMesh2_), INTENT(INOUT) :: obj
  CHARACTER(:), ALLOCATABLE :: ans

  INTEGER(I4B) :: unitno, ios
  CHARACTER(512) :: line, iomsg

  ans = ""
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="dam:", unitno=unitno)
  REWIND (unitno)
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    ans = ans//" "//TRIM(ADJUSTL(line))
  END DO readloop
  CLOSE (unitno)
END FUNCTION DisplayText

END PROGRAM main
