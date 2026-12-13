!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encode rank-3 and rank-4 arrays as VTK DataArray content
!
! EncodeVTKDataArray(x, fmt) with a rank-3 or rank-4 array writes the
! values in array element order (first index fastest), as
! RESHAPE(x, [SIZE(x)]) gives them.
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
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

! Test 1: rank-3 real values, ASCII
BLOCK
  REAL(DFP) :: x(2, 2, 2), y(8)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = RESHAPE([(REAL(ii, DFP), ii=1, 8)], [2, 2, 2])
  ans = EncodeVTKDataArray(x=x, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) y
  CALL OK(ios .EQ. 0, "rank3 real ASCII: text can be read")
  CALL OK(ALL(ABS(y - RESHAPE(x, [8])) .LT. tol), &
          "rank3 real ASCII: values")
END BLOCK

! Test 2: rank-3 integer values, ASCII
BLOCK
  INTEGER(I4B) :: x(2, 3, 2), y(12)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = RESHAPE([(ii - 6, ii=1, 12)], [2, 3, 2])
  ans = EncodeVTKDataArray(x=x, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) y
  CALL OK(ios .EQ. 0, "rank3 int ASCII: text can be read")
  CALL OK(ALL(y .EQ. RESHAPE(x, [12])), "rank3 int ASCII: values")
END BLOCK

! Test 3: rank-3 real and integer values, BINARY
BLOCK
  REAL(DFP) :: x(2, 2, 2), y(8)
  INTEGER(I4B) :: ix(2, 3, 2), iy(12)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(INT32) :: header
  x = RESHAPE([(REAL(ii, DFP) - 4.5_DFP, ii=1, 8)], [2, 2, 2])
  ans = EncodeVTKDataArray(x=x, fmt="BINARY")
  CALL DecodeReal(code=ans, header=header, vals=y)
  CALL OK(header .EQ. SIZE(x) * STORAGE_SIZE(x) / 8, &
          "rank3 real BINARY: header is the number of data bytes")
  CALL OK(ALL(y .EQ. RESHAPE(x, [8])), "rank3 real BINARY: values")

  ix = RESHAPE([(ii - 6, ii=1, 12)], [2, 3, 2])
  ans = EncodeVTKDataArray(x=ix, fmt="BINARY")
  CALL DecodeInt(code=ans, header=header, vals=iy)
  CALL OK(header .EQ. SIZE(ix) * STORAGE_SIZE(ix) / 8, &
          "rank3 int BINARY: header is the number of data bytes")
  CALL OK(ALL(iy .EQ. RESHAPE(ix, [12])), "rank3 int BINARY: values")
END BLOCK

! Test 4: rank-4 real values, ASCII
BLOCK
  REAL(DFP) :: x(2, 1, 2, 2), y(8)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = RESHAPE([(REAL(ii, DFP), ii=1, 8)], [2, 1, 2, 2])
  ans = EncodeVTKDataArray(x=x, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) y
  CALL OK(ios .EQ. 0, "rank4 real ASCII: text can be read")
  CALL OK(ALL(ABS(y - RESHAPE(x, [8])) .LT. tol), &
          "rank4 real ASCII: values")
END BLOCK

! Test 5: rank-4 integer values, ASCII
BLOCK
  INTEGER(I4B) :: x(2, 2, 1, 3), y(12)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = RESHAPE([(ii - 6, ii=1, 12)], [2, 2, 1, 3])
  ans = EncodeVTKDataArray(x=x, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) y
  CALL OK(ios .EQ. 0, "rank4 int ASCII: text can be read")
  CALL OK(ALL(y .EQ. RESHAPE(x, [12])), "rank4 int ASCII: values")
END BLOCK

! Test 6: rank-4 real and integer values, BINARY
BLOCK
  REAL(DFP) :: x(2, 1, 2, 2), y(8)
  INTEGER(I4B) :: ix(2, 2, 1, 3), iy(12)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(INT32) :: header
  x = RESHAPE([(REAL(ii, DFP) - 4.5_DFP, ii=1, 8)], [2, 1, 2, 2])
  ans = EncodeVTKDataArray(x=x, fmt="BINARY")
  CALL DecodeReal(code=ans, header=header, vals=y)
  CALL OK(header .EQ. SIZE(x) * STORAGE_SIZE(x) / 8, &
          "rank4 real BINARY: header is the number of data bytes")
  CALL OK(ALL(y .EQ. RESHAPE(x, [8])), "rank4 real BINARY: values")

  ix = RESHAPE([(ii - 6, ii=1, 12)], [2, 2, 1, 3])
  ans = EncodeVTKDataArray(x=ix, fmt="BINARY")
  CALL DecodeInt(code=ans, header=header, vals=iy)
  CALL OK(header .EQ. SIZE(ix) * STORAGE_SIZE(ix) / 8, &
          "rank4 int BINARY: header is the number of data bytes")
  CALL OK(ALL(iy .EQ. RESHAPE(ix, [12])), "rank4 int BINARY: values")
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
