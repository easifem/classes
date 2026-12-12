!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encode a rank-2 array as the content of a VTK DataArray
!
! EncodeVTKDataArray(x, fmt) with a rank-2 array x(1:m, 1:n) writes the
! values column by column: x(1,1), x(2,1), ..., x(m,1), x(1,2), ...
! A column usually holds the components of one point or one cell.
!
! - fmt="ASCII": the values as text, separated by blanks.
! - fmt="BINARY": base64 code of a 4-byte header (the number of data
!   bytes) followed by the raw bytes of the values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE befor64, ONLY: B64_DECODE
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
USE VTKDataArrayEncoder, ONLY: EncodeVTKDataArray
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-5_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: real values, ASCII, column by column
BLOCK
  REAL(DFP) :: x(3, 2), y(6)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, &
               4.0_DFP, 5.0_DFP, 6.0_DFP], [3, 2])
  ans = EncodeVTKDataArray(x=x, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) y
  CALL OK(ios .EQ. 0, "rank2 real ASCII: text can be read")
  CALL OK(ALL(ABS(y - RESHAPE(x, [6])) .LT. tol), &
          "rank2 real ASCII: values column by column")
END BLOCK

! Test 2: real values, ASCII, a column starts with a negative value
! The last value of a column must be separated from the first value
! of the next column by a blank.
BLOCK
  REAL(DFP) :: x(2, 2), y(4)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = RESHAPE([1.0_DFP, 2.0_DFP, -3.0_DFP, 4.0_DFP], [2, 2])
  ans = EncodeVTKDataArray(x=x, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) y
  CALL OK(ios .EQ. 0, "rank2 real ASCII negative: text can be read")
  CALL OK(ALL(ABS(y - RESHAPE(x, [4])) .LT. tol), &
          "rank2 real ASCII negative: values")
END BLOCK

! Test 3: integer values, ASCII
BLOCK
  INTEGER(I4B) :: x(2, 3), y(6)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = RESHAPE([1, 2, -3, 4, 0, 6], [2, 3])
  ans = EncodeVTKDataArray(x=x, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) y
  CALL OK(ios .EQ. 0, "rank2 int ASCII: text can be read")
  CALL OK(ALL(y .EQ. RESHAPE(x, [6])), "rank2 int ASCII: values")
END BLOCK

! Test 4: a single row (m=1), ASCII
BLOCK
  INTEGER(I4B) :: x(1, 3), y(3)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = RESHAPE([7, 8, 9], [1, 3])
  ans = EncodeVTKDataArray(x=x, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) y
  CALL OK(ios .EQ. 0, "rank2 int ASCII one row: text can be read")
  CALL OK(ALL(y .EQ. [7, 8, 9]), "rank2 int ASCII one row: values")
END BLOCK

! Test 5: real values, BINARY
BLOCK
  REAL(DFP) :: x(3, 2), y(6)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(INT32) :: header
  x = RESHAPE([1.0_DFP, -2.0_DFP, 3.0_DFP, &
               4.0_DFP, 5.5_DFP, -6.0_DFP], [3, 2])
  ans = EncodeVTKDataArray(x=x, fmt="BINARY")
  CALL DecodeReal(code=ans, header=header, vals=y)
  CALL OK(header .EQ. SIZE(x) * STORAGE_SIZE(x) / 8, &
          "rank2 real BINARY: header is the number of data bytes")
  CALL OK(ALL(y .EQ. RESHAPE(x, [6])), "rank2 real BINARY: values")
END BLOCK

! Test 6: integer values, BINARY
BLOCK
  INTEGER(I4B) :: x(2, 3), y(6)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(INT32) :: header
  x = RESHAPE([1, 2, -3, 4, 0, 6], [2, 3])
  ans = EncodeVTKDataArray(x=x, fmt="BINARY")
  CALL DecodeInt(code=ans, header=header, vals=y)
  CALL OK(header .EQ. SIZE(x) * STORAGE_SIZE(x) / 8, &
          "rank2 int BINARY: header is the number of data bytes")
  CALL OK(ALL(y .EQ. RESHAPE(x, [6])), "rank2 int BINARY: values")
END BLOCK

CONTAINS

! Decode base64 code into a 4-byte header and real values
SUBROUTINE DecodeReal(code, header, vals)
  CHARACTER(*), INTENT(IN) :: code
  INTEGER(INT32), INTENT(OUT) :: header
  REAL(DFP), INTENT(OUT) :: vals(:)
  INTEGER(INT8), ALLOCATABLE :: bytes(:)
  ALLOCATE (bytes(4 + SIZE(vals) * STORAGE_SIZE(vals) / 8))
  CALL B64_DECODE(code=code, n=bytes)
  header = TRANSFER(bytes(1:4), header)
  vals = TRANSFER(bytes(5:), vals, SIZE(vals))
END SUBROUTINE DecodeReal

! Decode base64 code into a 4-byte header and integer values
SUBROUTINE DecodeInt(code, header, vals)
  CHARACTER(*), INTENT(IN) :: code
  INTEGER(INT32), INTENT(OUT) :: header
  INTEGER(I4B), INTENT(OUT) :: vals(:)
  INTEGER(INT8), ALLOCATABLE :: bytes(:)
  ALLOCATE (bytes(4 + SIZE(vals) * STORAGE_SIZE(vals) / 8))
  CALL B64_DECODE(code=code, n=bytes)
  header = TRANSFER(bytes(1:4), header)
  vals = TRANSFER(bytes(5:), vals, SIZE(vals))
END SUBROUTINE DecodeInt

END PROGRAM main
