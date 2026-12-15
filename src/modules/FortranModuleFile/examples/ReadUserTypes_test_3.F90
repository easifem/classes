!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read user types twice, with an incomplete type in the file
!
! The test writes a module with the user type `A_` and the user type
! `B_`. The file ends before the END TYPE line of `B_`.
!
! The tests check that:
!
! - userTypes holds only `A_`, because `B_` is not complete,
! - a second call on the same object gives the same result,
! - userTypes is empty when the reading starts after `A_`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadUserTypes_test_3.txt"
CHARACTER(40), PARAMETER :: sample(9) = [CHARACTER(40) :: &
  & "MODULE Foo", &
  & "", &
  & "TYPE :: A_", &
  & "  INTEGER :: n", &
  & "  !! doc of n", &
  & "END TYPE A_", &
  & "", &
  & "TYPE :: B_", &
  & "  INTEGER :: m"]
INTEGER(I4B), PARAMETER :: endOfA = 6
!! line number of END TYPE A_

TYPE(FortranModuleFile_) :: obj
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()

! Test 1: the incomplete type is not in the list
BLOCK
  lineLoc = 0
  CALL obj%ReadUserTypes(lineLoc=lineLoc, numLineRead=numLineRead)
  isok = IsOnlyA()
  CALL OK(isok, "first call: userTypes holds only A_")
END BLOCK

! Test 2: call it again on the same object
BLOCK
  CALL obj%REWIND()
  lineLoc = 0
  CALL obj%ReadUserTypes(lineLoc=lineLoc, numLineRead=numLineRead)
  isok = IsOnlyA()
  CALL OK(isok, "second call: userTypes holds only A_")
END BLOCK

! Test 3: start after A_, there is no complete type left
BLOCK
  lineLoc = endOfA
  CALL obj%ReadUserTypes(lineLoc=lineLoc, numLineRead=numLineRead)
  isok = ALLOCATED(obj%userTypes)
  IF (isok) isok = SIZE(obj%userTypes) .EQ. 0
  CALL OK(isok, "start after A_: userTypes is empty")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

!----------------------------------------------------------------------------
!                                                                    IsOnlyA
!----------------------------------------------------------------------------

! Returns .TRUE. if userTypes holds A_ and nothing else
FUNCTION IsOnlyA() RESULT(ans)
  LOGICAL(LGT) :: ans
  TYPE(String) :: astr

  ans = ALLOCATED(obj%userTypes)
  IF (ans) ans = SIZE(obj%userTypes) .EQ. 1
  IF (ans) ans = ASSOCIATED(obj%userTypes(1)%ptr)
  IF (ans) THEN
    astr = obj%userTypes(1)%ptr%GetName()
    ans = astr%chars() .EQ. "A_"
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
