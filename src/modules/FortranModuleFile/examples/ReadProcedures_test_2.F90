!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read procedures twice, with an incomplete block in the file
!
! The test writes a module with the interface blocks of the subroutines
! `a` and `b`. The file ends before the END INTERFACE line of `b`.
!
! The tests check that:
!
! - procs holds only `a`, because the block of `b` is not complete,
! - a second call on the same object gives the same result,
! - procs is empty when the reading starts after the block of `a`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadProcedures_test_2.txt"
CHARACTER(40), PARAMETER :: sample(13) = [CHARACTER(40) :: &
  & "MODULE Foo", &
  & "", &
  & "INTERFACE", &
  & "  MODULE SUBROUTINE a(x)", &
  & "    INTEGER(I4B), INTENT(IN) :: x", &
  & "    !! input", &
  & "  END SUBROUTINE a", &
  & "END INTERFACE", &
  & "", &
  & "INTERFACE", &
  & "  MODULE SUBROUTINE b(y)", &
  & "    INTEGER(I4B), INTENT(IN) :: y", &
  & "  END SUBROUTINE b"]
INTEGER(I4B), PARAMETER :: endOfA = 8
!! line number of the END INTERFACE line of a

TYPE(FortranModuleFile_) :: obj
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()

! Test 1: the incomplete block is not in the list
BLOCK
  lineLoc = 0
  CALL obj%ReadProcedures(lineLoc=lineLoc, numLineRead=numLineRead)
  isok = IsOnlyA()
  CALL OK(isok, "first call: procs holds only a")
END BLOCK

! Test 2: call it again on the same object
BLOCK
  CALL obj%REWIND()
  lineLoc = 0
  CALL obj%ReadProcedures(lineLoc=lineLoc, numLineRead=numLineRead)
  isok = IsOnlyA()
  CALL OK(isok, "second call: procs holds only a")
END BLOCK

! Test 3: start after a, there is no complete block left
BLOCK
  lineLoc = endOfA
  CALL obj%ReadProcedures(lineLoc=lineLoc, numLineRead=numLineRead)
  isok = ALLOCATED(obj%procs)
  IF (isok) isok = SIZE(obj%procs) .EQ. 0
  CALL OK(isok, "start after a: procs is empty")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

!----------------------------------------------------------------------------
!                                                                    IsOnlyA
!----------------------------------------------------------------------------

! Returns .TRUE. if procs holds a and nothing else
FUNCTION IsOnlyA() RESULT(ans)
  LOGICAL(LGT) :: ans
  TYPE(String) :: astr

  ans = ALLOCATED(obj%procs)
  IF (ans) ans = SIZE(obj%procs) .EQ. 1
  IF (ans) ans = ASSOCIATED(obj%procs(1)%ptr)
  IF (ans) THEN
    astr = obj%procs(1)%ptr%GetName()
    ans = astr%chars() .EQ. "a"
  END IF
END FUNCTION IsOnlyA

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
