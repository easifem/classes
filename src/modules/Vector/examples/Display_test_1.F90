!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a Vector_
!
! Display writes to a scratch file, whose first lines are read back.
!
! The tests check that the file starts with the message and the
! isInitiated flag.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FPL, ONLY: FPL_Finalize
USE FPL, ONLY: FPL_Init
USE FPL, ONLY: ParameterList_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Vector_Class, ONLY: Vector_
IMPLICIT NONE

TYPE(Vector_) :: obj
TYPE(ParameterList_) :: param
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)
CALL FPL_Init()
CALL param%Initiate()
ierr = param%Set(key="tNodes", VALUE=[3_I4B])
ierr = param%Set(key="names", VALUE="U")
CALL obj%Initiate(param)

! Test 1: message and isInitiated go to unitNo
BLOCK
  CHARACTER(80) :: line1, line2
  INTEGER(I4B) :: iunit

  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL obj%Display(msg="my vector", unitNo=iunit)
  REWIND (iunit)
  READ (iunit, "(A)") line1
  READ (iunit, "(A)") line2
  CLOSE (iunit)
  CALL OK(line1 .EQ. "# my vector", "Display: message line")
  CALL OK(line2 .EQ. "# isInitiated : TRUE", "Display: isInitiated")
END BLOCK

CALL obj%DEALLOCATE()
CALL param%DEALLOCATE()
CALL FPL_Finalize()
END PROGRAM main
