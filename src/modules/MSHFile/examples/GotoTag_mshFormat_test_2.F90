!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: GotoTag accepts leading blanks and CRLF line ends
!
! The test writes three msh files: one with blanks before the tag, one
! with CRLF line ends, as on Windows, and one with both. GotoTag finds
! the tag in each file, and Read reads the format line.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
                           "./GotoTag_mshFormat_test_2_out.msh"
CHARACTER(*), PARAMETER :: cr = ACHAR(13)

CALL e%SetQuietMode(math%yes)
! A missing tag must give a failed check, not a stop
CALL e%SetStopOnError(math%no)

! Test 1: blanks before the tag
CALL CheckFile("  ", "", "Leading blanks: ")

! Test 2: CRLF line ends
CALL CheckFile("", cr, "CRLF: ")

! Test 3: both
CALL CheckFile("  ", cr, "Leading blanks and CRLF: ")

CALL e%SetStopOnError(math%yes)

CONTAINS

! Writes a msh file with prefix before and suffix after the text of each
! line, then checks GotoTag and Read
SUBROUTINE CheckFile(prefix, suffix, label)
  CHARACTER(*), INTENT(IN) :: prefix, suffix, label

  TYPE(mshFormat_) :: obj
  TYPE(TxtFile_) :: mshFile
  INTEGER(I4B) :: error, unitNo

  CALL mshFile%Initiate(filename=filename, status="REPLACE", &
                        action="WRITE")
  CALL mshFile%OPEN()
  unitNo = mshFile%GetUnitNo()
  WRITE (unitNo, "(A)") prefix//"$MeshFormat"//suffix
  WRITE (unitNo, "(A)") prefix//"2.2 0 8"//suffix
  WRITE (unitNo, "(A)") prefix//"$EndMeshFormat"//suffix
  CALL mshFile%DEALLOCATE()

  CALL mshFile%Initiate(filename=filename, status="OLD", action="READ")
  CALL mshFile%OPEN()

  error = 0
  CALL obj%GotoTag(mshFile=mshFile, error=error)
  CALL OK(error .EQ. 0, label//"GotoTag finds the tag")

  error = 0
  CALL obj%READ(mshFile=mshFile, error=error)
  CALL OK(error .EQ. 0, label//"Read gives no error")
  CALL OK(TRIM(obj%GetMeshFormat()) .EQ. "2.2 0 8", &
          label//"mesh format is '2.2 0 8'")

  CALL mshFile%DEALLOCATE(delete=math%yes)
  CALL obj%DEALLOCATE()
END SUBROUTINE CheckFile

END PROGRAM main
