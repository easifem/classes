!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Open a FortranFile_ with stream access
!
! An unformatted stream file is a plain sequence of bytes. It has no
! record length and no record markers.
!
! The tests check that:
!
! - a stream file is not a direct access file,
! - Open uses ACCESS="STREAM" without a record length,
! - the file holds only the bytes written to it,
! - a value is read back from its byte position,
! - direct access still uses ACCESS="DIRECT" and the record length.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranFile_Class, ONLY: FortranFile_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Open_test_2.bin"
INTEGER(I4B), PARAMETER :: values(3) = [10_I4B, 20_I4B, 30_I4B]
TYPE(FortranFile_) :: afile
CHARACTER(16) :: accessval
CHARACTER(256) :: iomsg
INTEGER(I4B) :: ioerr, val, nbytes, reclval

CALL e%SetQuietMode(math%yes)

! Test 1: write a stream file
BLOCK
  CALL afile%Initiate(filename=filename, access="stream", &
                      form="unformatted")
  CALL OK(.NOT. afile%IsDirect(), "stream: not direct")
  CALL afile%OPEN()
  INQUIRE (UNIT=afile%GetUnitNo(), ACCESS=accessval)
  CALL OK(TRIM(accessval) .EQ. "STREAM", "stream: access")
  WRITE (afile%GetUnitNo(), IOSTAT=ioerr, IOMSG=iomsg) values
  CALL OK(ioerr .EQ. 0, "stream: write")
  CALL afile%DEALLOCATE()
  INQUIRE (FILE=filename, SIZE=nbytes)
  CALL OK(nbytes .EQ. 12_I4B, "stream: file size")
END BLOCK

! Test 2: read the second value from byte 5
BLOCK
  CALL afile%Initiate(filename=filename, status="old", action="read", &
                      access="stream", form="unformatted")
  CALL afile%OPEN()
  val = 0
  READ (afile%GetUnitNo(), POS=5, IOSTAT=ioerr, IOMSG=iomsg) val
  CALL OK(ioerr .EQ. 0 .AND. val .EQ. values(2), "stream: read")
  CALL afile%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 3: direct access
BLOCK
  CALL afile%Initiate(filename=filename, access="direct", &
                      form="unformatted", recl=16_I4B)
  CALL OK(afile%IsDirect(), "direct: IsDirect")
  CALL afile%OPEN()
  INQUIRE (UNIT=afile%GetUnitNo(), ACCESS=accessval, RECL=reclval)
  CALL OK(TRIM(accessval) .EQ. "DIRECT" .AND. reclval .EQ. 16_I4B, &
          "direct: access and record length")
  CALL afile%DEALLOCATE(delete=math%yes)
END BLOCK

END PROGRAM main
