!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display an earthen dam model to a file unit
!
! Display writes recombineAll and filename, then for each of points,
! lines, surfaces and physicalGroups whether it is allocated, and each
! associated entry with its own Display.
!
! The model is read from the table [dam] of GmshEarthenDamMesh2.toml.
! The test writes to a text file and reads it back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshEarthenDamMesh2_Class, ONLY: GmshEarthenDamMesh2_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshEarthenDamMesh2.toml"
CHARACTER(*), PARAMETER :: fname = "./Display_test_1_out.txt"
TYPE(GmshEarthenDamMesh2_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%ImportFromToml(tomlName="dam", filename=filename)

! Test 1: the message and every component are written
BLOCK
  TYPE(TxtFile_) :: afile
  TYPE(String), ALLOCATABLE :: lines(:)
  CHARACTER(:), ALLOCATABLE :: txt
  INTEGER(I4B) :: ii

  CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL obj%Display(msg="earthen dam", unitno=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)

  txt = ""
  DO ii = 1, SIZE(lines)
    txt = txt//" "//TRIM(ADJUSTL(lines(ii)%chars()))
  END DO

  CALL OK(INDEX(txt, "earthen dam") .GT. 0, "msg is written")
  CALL OK(INDEX(txt, "recombineAll:") .GT. 0, "recombineAll is written")
  CALL OK(INDEX(txt, "filename:") .GT. 0, "filename is written")
  CALL OK(INDEX(txt, "points ALLOCATED: TRUE") .GT. 0, &
          "points are allocated")
  CALL OK(INDEX(txt, "lines ALLOCATED: TRUE") .GT. 0, &
          "lines are allocated")
  CALL OK(INDEX(txt, "surfaces ALLOCATED: TRUE") .GT. 0, &
          "surfaces are allocated")
  CALL OK(INDEX(txt, "physicalGroups ALLOCATED: TRUE") .GT. 0, &
          "physicalGroups are allocated")
  CALL OK(INDEX(txt, "points(1):") .GT. 0, "point 1 is displayed")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
