!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Find interface blocks, moving backward
!
! The test writes a file with an INTERFACE block on the first line and
! an ABSTRACT INTERFACE block after it. It reads the whole file and
! then searches backward.
!
! The tests check that:
!
! - the ABSTRACT INTERFACE block is found first, with caseType 2,
! - the INTERFACE block on the first line is found next, with
!   caseType 1, and the file is left at its start.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "SearchProceduresBack_test_1.txt"
CHARACTER(32), PARAMETER :: sample(8) = [CHARACTER(32) :: &
  & "INTERFACE", &
  & "  MODULE SUBROUTINE a()", &
  & "  END SUBROUTINE a", &
  & "END INTERFACE", &
  & "ABSTRACT INTERFACE", &
  & "  SUBROUTINE b()", &
  & "  END SUBROUTINE b", &
  & "END INTERFACE"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead, caseType, iline, iostat
LOGICAL(LGT) :: isFound
CHARACTER(256) :: iomsg

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0
DO iline = 1, SIZE(sample)
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=iomsg)
  lineLoc = lineLoc + 1
END DO

! Test 1: ABSTRACT INTERFACE
BLOCK
  CALL obj%SearchProceduresBack(aline=aline, lineLoc=lineLoc, &
                                numLineRead=numLineRead, &
                                isFound=isFound, caseType=caseType)
  CALL OK(isFound .AND. caseType .EQ. 2, &
          "ABSTRACT INTERFACE found first")
  CALL OK(lineLoc .EQ. 4, "lineLoc before ABSTRACT INTERFACE")
END BLOCK

! Test 2: INTERFACE on the first line
BLOCK
  CALL obj%SearchProceduresBack(aline=aline, lineLoc=lineLoc, &
                                numLineRead=numLineRead, &
                                isFound=isFound, caseType=caseType)
  CALL OK(isFound .AND. caseType .EQ. 1, &
          "INTERFACE on the first line found")
  CALL OK(lineLoc .EQ. 0, "lineLoc at the start of the file")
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
