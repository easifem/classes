!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write data arrays in raw appended format
!
! With dataFormat=VTK_RAW_APPENDED, WriteDataArray writes a
! self-closing DataArray tag with the offset of the data. Close writes
! the bytes of all arrays in the AppendedData element, after an
! underscore. Each array has a 4-byte header with the size of its data
! in bytes, followed by the bytes of the values.
!
! The test reads the whole file as bytes and takes each array from its
! offset.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTK_RAW_APPENDED
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
USE VTKFile_Class, ONLY: VTKFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteDataArray_test_4.vtu"
! 10 is the code of the line feed; it must stay a plain byte
INTEGER(I4B), PARAMETER :: ids(3) = [1, 10, -3]
REAL(DFP), PARAMETER :: p(2) = [1.0_DFP, -2.5_DFP]
INTEGER(I4B), PARAMETER :: idsByte = SIZE(ids) * STORAGE_SIZE(ids) / 8
INTEGER(I4B), PARAMETER :: pByte = SIZE(p) * STORAGE_SIZE(p) / 8

TYPE(VTKFile_) :: obj
CHARACTER(:), ALLOCATABLE :: text
INTEGER(I4B) :: start

CALL e%SetQuietMode(math%yes)

CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataFormat=VTK_RAW_APPENDED, &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)
CALL obj%WriteDataArray(name=String("ids"), x=ids)
CALL obj%WriteDataArray(name=String("p"), x=p)
CALL obj%CLOSE()

text = ReadFile(filename)

! Test 1: the AppendedData tag has the raw encoding
BLOCK
  INTEGER(I4B) :: n

  n = INDEX(text, '<AppendedData encoding="raw">')
  CALL OK(n .GT. 0, "WriteDataArray (raw): AppendedData tag")
  ! The data starts after the first underscore of the element
  start = n + INDEX(text(MAX(n, 1):), "_")
END BLOCK

! Test 2: header and values of the first array, at offset 0
BLOCK
  INTEGER(I4B) :: offset, y(SIZE(ids))
  INTEGER(INT32) :: header

  offset = GetOffset(text, "ids")
  CALL OK(offset .EQ. 0, "WriteDataArray (raw): offset of first array")
  header = TRANSFER(text(start + offset:start + offset + 3), header)
  CALL OK(header .EQ. idsByte, "WriteDataArray (raw): first header")
  y = TRANSFER(text(start + offset + 4:start + offset + 3 + idsByte), &
               y, SIZE(y))
  CALL OK(ALL(y .EQ. ids), "WriteDataArray (raw): first values")
END BLOCK

! Test 3: header and values of the second array, at its offset
BLOCK
  INTEGER(I4B) :: offset
  INTEGER(INT32) :: header
  REAL(DFP) :: y(SIZE(p))

  offset = GetOffset(text, "p")
  CALL OK(offset .EQ. 4 + idsByte, &
          "WriteDataArray (raw): offset of second array")
  header = TRANSFER(text(start + offset:start + offset + 3), header)
  CALL OK(header .EQ. pByte, "WriteDataArray (raw): second header")
  y = TRANSFER(text(start + offset + 4:start + offset + 3 + pByte), &
               y, SIZE(y))
  CALL OK(ALL(y .EQ. p), "WriteDataArray (raw): second values")
END BLOCK

! Test 4: a line feed and the end tags follow the data
BLOCK
  INTEGER(I4B) :: n, n1, n2

  n = start + 8 + idsByte + pByte
  CALL OK(text(n:n) .EQ. CHAR_LF, &
          "WriteDataArray (raw): line feed after the data")
  n1 = INDEX(text(n:), "</AppendedData>")
  n2 = INDEX(text(n:), "</VTKFile>")
  CALL OK(n1 .GT. 0, "WriteDataArray (raw): </AppendedData> written")
  CALL OK(n2 .GT. n1, "WriteDataArray (raw): </VTKFile> is last")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

! Return all bytes of a file.
FUNCTION ReadFile(fname) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(:), ALLOCATABLE :: ans
  !! the bytes of the file
  INTEGER(I4B) :: unitNo, nByte

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ", &
        ACCESS="STREAM", FORM="UNFORMATTED")
  INQUIRE (UNIT=unitNo, SIZE=nByte)
  ALLOCATE (CHARACTER(nByte) :: ans)
  READ (unitNo) ans
  CLOSE (unitNo)
END FUNCTION ReadFile

! Return the offset in the DataArray tag with the given name; -1 if
! there is none.
FUNCTION GetOffset(atext, name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: atext
  !! text of the file
  CHARACTER(*), INTENT(IN) :: name
  !! name of the data array
  INTEGER(I4B) :: ans
  !! the offset
  CHARACTER(*), PARAMETER :: key = 'offset="'
  INTEGER(I4B) :: i1, i2

  ans = -1
  i1 = INDEX(atext, 'Name="'//name//'"')
  IF (i1 .EQ. 0) RETURN
  i2 = INDEX(atext(i1:), key)
  IF (i2 .EQ. 0) RETURN
  i1 = i1 + i2 - 1 + LEN(key)
  i2 = INDEX(atext(i1:), '"')
  READ (atext(i1:i1 + i2 - 2), *) ans
END FUNCTION GetOffset

END PROGRAM main
