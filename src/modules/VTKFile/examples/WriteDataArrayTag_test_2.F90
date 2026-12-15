!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Numbers in a DataArray tag have no padding
!
! WriteDataArrayTag writes NumberOfComponents, NumberOfTuples and
! offset without blanks inside the quotes.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteDataArrayTag_test_2.vtu"
INTEGER(INT32), PARAMETER :: x(3) = [1_INT32, 2_INT32, 3_INT32]
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

! The default format is appended, so each tag has an offset
CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)
CALL obj%WriteDataArray(name=String("a"), x=x)
CALL obj%WriteDataArray(name=String("b"), x=x, isTuples=math%yes)
CALL obj%CLOSE()

! Test 1: the first array
CALL OK(HasText('Name="a"', ' NumberOfComponents="1"'), &
        "WriteDataArrayTag: NumberOfComponents without padding")
CALL OK(HasText('Name="a"', ' offset="0"'), &
        "WriteDataArrayTag: offset 0 without padding")

! Test 2: the second array; the first one takes 24 characters
CALL OK(HasText('Name="b"', ' NumberOfTuples="3"'), &
        "WriteDataArrayTag: NumberOfTuples without padding")
CALL OK(HasText('Name="b"', ' offset="24"'), &
        "WriteDataArrayTag: offset 24 without padding")

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

! Return true if the first line with key has the given text.
FUNCTION HasText(key, text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: key
  !! text that selects the line
  CHARACTER(*), INTENT(IN) :: text
  !! text to look for in this line
  LOGICAL :: ans
  !! true if the line has the text
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  ans = .FALSE.
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, key) .GT. 0) THEN
      ans = INDEX(aline, text) .GT. 0
      EXIT readLoop
    END IF
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION HasText

END PROGRAM main
