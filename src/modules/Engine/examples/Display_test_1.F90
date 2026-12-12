!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Display method of NativeSerialEngine class
!
! Display writes the message and then the engine name. The test
! writes to a scratch file and reads the two lines back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE NativeSerialEngine_Class, ONLY: NativeSerialEngine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(NativeSerialEngine_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Display on the screen
CALL obj%Display(msg="NativeSerialEngine:")

! Test 2: Display to a file writes the message and the engine name
BLOCK
  INTEGER(I4B) :: unitno, ios1, ios2
  CHARACTER(128) :: line1, line2, iomsg

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE", &
        form="FORMATTED")
  CALL obj%Display(msg="my engine", unitno=unitno)
  REWIND (unitno)

  line1 = ""
  line2 = ""
  READ (unitno, "(A)", iostat=ios1, iomsg=iomsg) line1
  READ (unitno, "(A)", iostat=ios2, iomsg=iomsg) line2
  CLOSE (unitno)

  CALL OK(ios1 .EQ. 0 .AND. ios2 .EQ. 0, "Display: two lines written")
  CALL OK(INDEX(line1, "my engine") .GT. 0, "Display: message")
  CALL OK(INDEX(line2, TypeEngineOpt%native_serial) .GT. 0, &
          "Display: engine name")
END BLOCK

END PROGRAM main
