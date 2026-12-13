!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read all procedure interfaces of a module with ReadProcedures
!
! The test writes a module with two interface blocks: subroutine `a`,
! with a docblock and a documented argument, and function `b`, with
! one argument and a result. It reads the first two lines and then the
! procedures.
!
! The tests check that:
!
! - procs has two entries, both associated,
! - the names are `a` and `b`, in that order.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadProcedures_test_1.txt"
CHARACTER(40), PARAMETER :: sample(21) = [CHARACTER(40) :: &
  & "MODULE Foo", &
  & "IMPLICIT NONE", &
  & "", &
  & "!> author: Me", &
  & "! summary: Sub a", &
  & "", &
  & "INTERFACE", &
  & "  MODULE SUBROUTINE a(x)", &
  & "    INTEGER(I4B), INTENT(IN) :: x", &
  & "    !! input", &
  & "  END SUBROUTINE a", &
  & "END INTERFACE", &
  & "", &
  & "INTERFACE", &
  & "  MODULE FUNCTION b(y) RESULT(ans)", &
  & "    REAL(DFP), INTENT(IN) :: y", &
  & "    REAL(DFP) :: ans", &
  & "  END FUNCTION b", &
  & "END INTERFACE", &
  & "", &
  & "END MODULE Foo"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isFound, isok

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0
CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                         numLineRead=numLineRead, isFound=isFound, &
                         readSingleLine=math%no)
CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                         numLineRead=numLineRead, isFound=isFound, &
                         readSingleLine=math%no)

CALL obj%ReadProcedures(lineLoc=lineLoc, numLineRead=numLineRead)

! Test 1: two procedures
BLOCK
  isok = ALLOCATED(obj%procs)
  IF (isok) isok = SIZE(obj%procs) .EQ. 2
  IF (isok) isok = ASSOCIATED(obj%procs(1)%ptr) .AND. &
                   ASSOCIATED(obj%procs(2)%ptr)
  CALL OK(isok, "two procedures, both associated")
END BLOCK

! Test 2: the names
BLOCK
  IF (isok) THEN
    aline = obj%procs(1)%ptr%GetName()
    isok = aline%chars() .EQ. "a"
    aline = obj%procs(2)%ptr%GetName()
    isok = isok .AND. aline%chars() .EQ. "b"
  END IF
  CALL OK(isok, "names are a and b")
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
