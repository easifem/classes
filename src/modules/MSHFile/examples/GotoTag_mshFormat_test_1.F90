!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GotoTag moves the file to the $MeshFormat tag
!
! GotoTag reads lines until it finds $MeshFormat. The next line
! read from the file is then the format line. The file has a
! $Comments section before the tag.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./meshdata/mshFormat_v41.msh"
TYPE(mshFormat_) :: obj
TYPE(TxtFile_) :: mshFile

CALL e%SetQuietMode(math%yes)

CALL mshFile%Initiate(filename=fname, status="OLD", action="READ")
CALL mshFile%OPEN()

! Test 1: GotoTag finds the tag and the next line is the format line
BLOCK
  INTEGER(I4B) :: error
  CHARACTER(32) :: aline

  error = 0
  CALL obj%GotoTag(mshFile=mshFile, error=error)
  CALL OK(error .EQ. 0, "GotoTag: error is zero")

  CALL mshFile%READ(val=aline)
  CALL OK(TRIM(aline) .EQ. "4.1 0 8", "GotoTag: next line is '4.1 0 8'")
END BLOCK

CALL mshFile%DEALLOCATE()
CALL obj%DEALLOCATE()

END PROGRAM main
