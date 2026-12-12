!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Count the procedures of a module with GetTotalProcedures
!
! The test writes a module with an INTERFACE block for subroutine `a`,
! an ABSTRACT INTERFACE block for subroutine `b`, and a generic
! interface block that only lists `a` with MODULE PROCEDURE. It reads
! the MODULE line and then counts the procedures.
!
! The tests check that:
!
! - the two procedures `a` and `b` are counted, and the generic block,
!   which declares no new procedure, is not,
! - the file is left where it was before the call.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "GetTotalProcedures_test_1.txt"
CHARACTER(40), PARAMETER :: sample(14) = [CHARACTER(40) :: &
  & "MODULE Foo", &
  & "INTERFACE", &
  & "  MODULE SUBROUTINE a(x)", &
  & "    INTEGER(I4B), INTENT(IN) :: x", &
  & "  END SUBROUTINE a", &
  & "END INTERFACE", &
  & "ABSTRACT INTERFACE", &
  & "  SUBROUTINE b()", &
  & "  END SUBROUTINE b", &
  & "END INTERFACE", &
  & "INTERFACE Generic", &
  & "  MODULE PROCEDURE a", &
  & "END INTERFACE Generic", &
  & "END MODULE Foo"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead, ans
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0
CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                         numLineRead=numLineRead, isFound=isFound, &
                         readSingleLine=math%no)

! Test 1: count the procedures
BLOCK
  ans = obj%GetTotalProcedures(lineLoc=lineLoc)
  CALL OK(ans .EQ. 2, "two procedures, generic block not counted")
END BLOCK

! Test 2: the file position is restored
BLOCK
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "INTERFACE", "position is restored")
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
