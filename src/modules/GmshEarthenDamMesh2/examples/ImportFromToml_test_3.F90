!> author: Shion Shimizu
! date: 2026-12-22
! summary: ImportFromToml prints the table when printToml is true
!
! With printToml = yes, ImportFromToml(tomlName, filename) prints the
! table [empty] of GmshEarthenDamMesh2.toml to the screen ("toml
! config = empty") before it imports the object. The import itself is
! the same as without printToml: [empty] has no key, so filename gets
! its default EarthenDamMesh2.msh.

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
CHARACTER(*), PARAMETER :: fname = "./ImportFromToml_test_3_out.txt"
TYPE(GmshEarthenDamMesh2_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = yes prints the table and imports the object
BLOCK
  TYPE(TxtFile_) :: afile
  TYPE(String), ALLOCATABLE :: lines(:)
  CHARACTER(:), ALLOCATABLE :: txt
  INTEGER(I4B) :: ii

  CALL obj%ImportFromToml(tomlName="empty", filename=filename, &
                          printToml=math%yes)

  CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL obj%Display(msg="empty:", unitno=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)

  txt = ""
  DO ii = 1, SIZE(lines)
    txt = txt//" "//TRIM(ADJUSTL(lines(ii)%chars()))
  END DO

  CALL OK(INDEX(txt, "EarthenDamMesh2.msh") .GT. 0, &
          "print yes: default filename")
  CALL OK(INDEX(txt, "points ALLOCATED: TRUE") .GT. 0, &
          "print yes: points allocated")
END BLOCK

END PROGRAM main
