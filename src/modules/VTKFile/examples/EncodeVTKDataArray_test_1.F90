!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encode a rank-1 array as the content of a VTK DataArray
!
! EncodeVTKDataArray(x, fmt) returns the text that goes between the
! DataArray tags of a VTK XML file.
!
! - fmt="ASCII": the values as text, separated by blanks.
! - fmt="BINARY": base64 code of a 4-byte header (the number of data
!   bytes) followed by the raw bytes of the values.
!
! The checks read the ASCII text back with a list-directed READ, and
! decode the BINARY text with B64_DECODE.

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

! Test 1: real values, ASCII
BLOCK
  REAL(DFP) :: x(3), y(3)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = [1.0_DFP, 2.5_DFP, 0.0_DFP]
  ans = EncodeVTKDataArray(x=x, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) y
  CALL OK(ios .EQ. 0, "rank1 real ASCII: text can be read")
  CALL OK(ALL(ABS(y - x) .LT. tol), "rank1 real ASCII: values")
END BLOCK

! Test 2: negative real values, ASCII
! Each value must be separated from the next one by a blank.
BLOCK
  REAL(DFP) :: x(3), y(3)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = [1.0_DFP, -2.0_DFP, -3.0_DFP]
  ans = EncodeVTKDataArray(x=x, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) y
  CALL OK(ios .EQ. 0, "rank1 real ASCII negative: text can be read")
  CALL OK(ALL(ABS(y - x) .LT. tol), "rank1 real ASCII negative: values")
END BLOCK

! Test 3: integer values, ASCII
BLOCK
  INTEGER(I4B) :: x(4), y(4)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = [1, -2, 0, 30]
  ans = EncodeVTKDataArray(x=x, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) y
  CALL OK(ios .EQ. 0, "rank1 int ASCII: text can be read")
  CALL OK(ALL(y .EQ. x), "rank1 int ASCII: values")
END BLOCK

! Test 4: real values, BINARY
BLOCK
  REAL(DFP) :: x(3), y(3)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(INT32) :: header
  x = [1.0_DFP, -2.5_DFP, 4.0_DFP]
  ans = EncodeVTKDataArray(x=x, fmt="BINARY")
  CALL DecodeReal(code=ans, header=header, vals=y)
  CALL OK(header .EQ. SIZE(x) * STORAGE_SIZE(x) / 8, &
          "rank1 real BINARY: header is the number of data bytes")
  CALL OK(ALL(y .EQ. x), "rank1 real BINARY: values")
END BLOCK

! Test 5: integer values, BINARY
BLOCK
  INTEGER(I4B) :: x(4), y(4)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(INT32) :: header
  x = [1, -2, 0, 30]
  ans = EncodeVTKDataArray(x=x, fmt="BINARY")
  CALL DecodeInt(code=ans, header=header, vals=y)
  CALL OK(header .EQ. SIZE(x) * STORAGE_SIZE(x) / 8, &
          "rank1 int BINARY: header is the number of data bytes")
  CALL OK(ALL(y .EQ. x), "rank1 int BINARY: values")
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
