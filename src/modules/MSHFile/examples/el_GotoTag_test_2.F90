!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: GotoTag accepts leading blanks and CRLF line ends
!
! The test writes three msh files: one with blanks before each line, one
! with CRLF line ends, as on Windows, and one with both. GotoTag of
! mshElements_, mshNodes_, mshEntity_ and mshPhysicalNames_ finds its tag
! in each file. The next line starts with a number that is different for
! each section.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshElements_Class, ONLY: mshElements_
USE mshEntity_Class, ONLY: mshEntity_
USE mshNodes_Class, ONLY: mshNodes_
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./el_GotoTag_test_2_out.msh"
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
! line, then checks GotoTag of each class
SUBROUTINE CheckFile(prefix, suffix, label)
  CHARACTER(*), INTENT(IN) :: prefix, suffix, label

  TYPE(mshElements_) :: elements
  TYPE(mshEntity_) :: entity
  TYPE(mshNodes_) :: nodes
  TYPE(mshPhysicalNames_) :: names
  TYPE(TxtFile_) :: mshFile
  INTEGER(I4B) :: error, unitNo

  CALL mshFile%Initiate(filename=filename, status="REPLACE", &
                        action="WRITE")
  CALL mshFile%OPEN()
  unitNo = mshFile%GetUnitNo()
  WRITE (unitNo, "(A)") prefix//"$PhysicalNames"//suffix
  WRITE (unitNo, "(A)") prefix//"11"//suffix
  WRITE (unitNo, "(A)") prefix//"$EndPhysicalNames"//suffix
  WRITE (unitNo, "(A)") prefix//"$Entities"//suffix
  WRITE (unitNo, "(A)") prefix//"12 0 0 0"//suffix
  WRITE (unitNo, "(A)") prefix//"$EndEntities"//suffix
  WRITE (unitNo, "(A)") prefix//"$Nodes"//suffix
  WRITE (unitNo, "(A)") prefix//"13 0 0 0"//suffix
  WRITE (unitNo, "(A)") prefix//"$EndNodes"//suffix
  WRITE (unitNo, "(A)") prefix//"$Elements"//suffix
  WRITE (unitNo, "(A)") prefix//"14 0 0 0"//suffix
  WRITE (unitNo, "(A)") prefix//"$EndElements"//suffix
  CALL mshFile%DEALLOCATE()

  CALL mshFile%Initiate(filename=filename, status="OLD", action="READ")
  CALL mshFile%OPEN()

  error = 0
  CALL names%GotoTag(mshFile=mshFile, error=error)
  CALL CheckNext(mshFile, error, 11_I4B, label//"$PhysicalNames")

  error = 0
  CALL entity%GotoTag(mshFile=mshFile, error=error)
  CALL CheckNext(mshFile, error, 12_I4B, label//"$Entities")

  error = 0
  CALL nodes%GotoTag(mshFile=mshFile, error=error)
  CALL CheckNext(mshFile, error, 13_I4B, label//"$Nodes")

  error = 0
  CALL elements%GotoTag(mshFile=mshFile, error=error)
  CALL CheckNext(mshFile, error, 14_I4B, label//"$Elements")

  CALL mshFile%DEALLOCATE(delete=math%yes)
END SUBROUTINE CheckFile

! Checks that GotoTag gave no error and that the next line starts with
! the given number
SUBROUTINE CheckNext(mshFile, error, expected, label)
  TYPE(TxtFile_), INTENT(INOUT) :: mshFile
  INTEGER(I4B), INTENT(IN) :: error, expected
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B) :: val

  CALL OK(error .EQ. 0, label//" is found")
  IF (error .EQ. 0) THEN
    READ (mshFile%GetUnitNo(), *) val
    CALL OK(val .EQ. expected, label//": next line")
  END IF
END SUBROUTINE CheckNext

END PROGRAM main
