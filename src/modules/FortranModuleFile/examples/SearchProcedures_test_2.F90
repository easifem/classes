!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Skip generic blocks that only list names in SearchProcedures
!
! The test writes a file with two generic blocks that only list names,
! then a named block with an interface body, then a third generic block.
!
! The tests check that:
!
! - the generic blocks with `MODULE PROCEDURE` and `PROCEDURE` are
!   skipped,
! - the named block with a subroutine body is found, and its first
!   statement is still unread,
! - isFound is false when only a generic block is left.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "SearchProcedures_test_2.txt"
CHARACTER(32), PARAMETER :: sample(15) = [CHARACTER(32) :: &
  & "INTERFACE Foo", &
  & "  MODULE PROCEDURE a", &
  & "END INTERFACE Foo", &
  & "INTERFACE Bar", &
  & "  PROCEDURE a", &
  & "END INTERFACE Bar", &
  & "INTERFACE Baz", &
  & "  !! a comment", &
  & "", &
  & "  MODULE SUBROUTINE b()", &
  & "  END SUBROUTINE b", &
  & "END INTERFACE Baz", &
  & "INTERFACE Foo", &
  & "  MODULE PROCEDURE b", &
  & "END INTERFACE Foo"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead, caseType
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0

! Test 1: the named block with a subroutine body
BLOCK
  CALL obj%SearchProcedures(aline=aline, lineLoc=lineLoc, &
                            numLineRead=numLineRead, isFound=isFound, &
                            caseType=caseType)
  CALL OK(isFound .AND. caseType .EQ. 1, "named block with a body is found")
  CALL OK(aline%chars() .EQ. "INTERFACE Baz", "generic blocks are skipped")
  CALL OK(lineLoc .EQ. 7 .AND. numLineRead .EQ. 7, &
          "lineLoc and numLineRead at the named block")
END BLOCK

! Test 2: the first statement of the block is unread
BLOCK
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "MODULE SUBROUTINE b()", &
          "first statement of the block is read next")
  CALL OK(lineLoc .EQ. 10, "lineLoc at the first statement")
END BLOCK

! Test 3: only a generic block is left
BLOCK
  CALL obj%SearchProcedures(aline=aline, lineLoc=lineLoc, &
                            numLineRead=numLineRead, isFound=isFound, &
                            caseType=caseType)
  CALL OK(.NOT. isFound, "only a generic block left: isFound is false")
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
