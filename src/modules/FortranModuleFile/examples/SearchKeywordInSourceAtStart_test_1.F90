!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Find a keyword at the start of a Fortran line
!
! The test writes a short file with a comment and three Fortran lines.
! It searches the Fortran lines for a keyword.
!
! The tests check that:
!
! - the search skips comments and other lines and stops at the keyword
!   line,
! - with readSingleLine true only one line is read, and isFound is
!   false when that line has no keyword,
! - at the end of the file isFound is false.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "SearchKeywordInSourceAtStart_test_1.txt"
CHARACTER(24), PARAMETER :: sample(4) = [CHARACTER(24) :: &
  & "! comment", &
  & "IMPLICIT NONE", &
  & "MODULE Foo", &
  & "x = 1"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0

! Test 1: search for MODULE
BLOCK
  CALL obj%SearchKeywordInSourceAtStart( &
    aline=aline, keyword="MODULE", lineLoc=lineLoc, &
    numLineRead=numLineRead, isFound=isFound)
  CALL OK(isFound .AND. aline%chars() .EQ. "MODULE Foo", "MODULE found")
  CALL OK(lineLoc .EQ. 3 .AND. numLineRead .EQ. 3, &
          "lineLoc and numLineRead at the MODULE line")
END BLOCK

! Test 2: readSingleLine reads one line only
BLOCK
  CALL obj%SearchKeywordInSourceAtStart( &
    aline=aline, keyword="MODULE", lineLoc=lineLoc, &
    numLineRead=numLineRead, isFound=isFound, readSingleLine=math%yes)
  CALL OK(.NOT. isFound, "single line: isFound is false")
  CALL OK(aline%chars() .EQ. "x = 1", "single line: aline is that line")
  CALL OK(lineLoc .EQ. 4, "single line: lineLoc")
END BLOCK

! Test 3: end of file
BLOCK
  CALL obj%SearchKeywordInSourceAtStart( &
    aline=aline, keyword="END", lineLoc=lineLoc, &
    numLineRead=numLineRead, isFound=isFound)
  CALL OK(.NOT. isFound, "end of file: isFound is false")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

!----------------------------------------------------------------------------
!                                                                WriteSample
!----------------------------------------------------------------------------

! Write the sample lines to a text file
SUBROUTINE WriteSample(filename)
  CHARACTER(*), INTENT(IN) :: filename
  INTEGER(I4B) :: iunit, ii

  OPEN (newunit=iunit, file=filename, status="replace", action="write")
  DO ii = 1, SIZE(sample)
    WRITE (iunit, "(A)") TRIM(sample(ii))
  END DO
  CLOSE (iunit)
END SUBROUTINE WriteSample

END PROGRAM main
