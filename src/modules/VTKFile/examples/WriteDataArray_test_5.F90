!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write INT64 data arrays in appended format
!
! In an appended format, the values of INT64 arrays go to the
! AppendedData element, like the values of the other kinds. The array
! written after them must start at its offset.
!
! The file uses VTK_RAW_APPENDED. Each array has a 4-byte header with
! the size of its data in bytes, followed by the bytes of the values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTK_RAW_APPENDED
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
USE VTKFile_Class, ONLY: VTKFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteDataArray_test_5.vtu"
! The second value does not fit in 32 bits
INTEGER(INT64), PARAMETER :: a(2) = [1_INT64, 5000000000_INT64]
INTEGER(INT64), PARAMETER :: b(2, 2) = &
                             RESHAPE([1_INT64, 2_INT64, &
                                      3_INT64, 4_INT64], [2, 2])
INTEGER(INT64), PARAMETER :: x(2) = [1_INT64, 4_INT64]
INTEGER(INT64), PARAMETER :: y(2) = [2_INT64, 5_INT64]
INTEGER(INT64), PARAMETER :: z(2) = [3_INT64, 6_INT64]
REAL(DFP), PARAMETER :: p(1) = [-2.5_DFP]

TYPE(VTKFile_) :: obj
CHARACTER(:), ALLOCATABLE :: text
INTEGER(I4B) :: start

CALL e%SetQuietMode(math%yes)

CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataFormat=VTK_RAW_APPENDED, &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)
CALL obj%WriteDataArray(name=String("a"), x=a)
CALL obj%WriteDataArray(name=String("b"), x=b)
CALL obj%WriteDataArray(name=String("xyz"), x=x, y=y, z=z)
CALL obj%WriteDataArray(name=String("p"), x=p)
CALL obj%CLOSE()

text = ReadFile(filename)

! The data starts after the first underscore of AppendedData
start = INDEX(text, "<AppendedData ")
start = start + INDEX(text(MAX(start, 1):), "_")

! Test 1: rank-1 INT64 array
CALL CheckInt64(name="a", ref=a, msg="WriteDataArray (INT64 rank 1)")

! Test 2: rank-2 INT64 array, column by column
CALL CheckInt64(name="b", ref=RESHAPE(b, [4]), &
                msg="WriteDataArray (INT64 rank 2)")

! Test 3: INT64 coordinates, point by point
CALL CheckInt64(name="xyz", &
                ref=[x(1), y(1), z(1), x(2), y(2), z(2)], &
                msg="WriteDataArray (INT64 xyz)")

! Test 4: the array after the INT64 arrays starts at its offset
BLOCK
  INTEGER(I4B) :: n
  INTEGER(INT32) :: header
  REAL(DFP) :: v(1)
  INTEGER(I4B), PARAMETER :: nByte = STORAGE_SIZE(p) / 8

  n = start + GetOffset(text, "p")
  header = TRANSFER(text(n:n + 3), header)
  CALL OK(header .EQ. nByte, "WriteDataArray (after INT64): header")
  v = TRANSFER(text(n + 4:n + 3 + nByte), v, 1)
  CALL OK(ALL(v .EQ. p), "WriteDataArray (after INT64): values")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

! Check the header and the values of an INT64 array at its offset.
SUBROUTINE CheckInt64(name, ref, msg)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the data array
  INTEGER(INT64), INTENT(IN) :: ref(:)
  !! expected values
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the checks
  INTEGER(I4B) :: n
  INTEGER(INT32) :: header
  INTEGER(INT64) :: v(SIZE(ref))

  n = start + GetOffset(text, name)
  header = TRANSFER(text(n:n + 3), header)
  CALL OK(header .EQ. 8 * SIZE(ref), msg//": header")
  v = TRANSFER(text(n + 4:n + 3 + 8 * SIZE(ref)), v, SIZE(v))
  CALL OK(ALL(v .EQ. ref), msg//": values")
END SUBROUTINE CheckInt64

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
