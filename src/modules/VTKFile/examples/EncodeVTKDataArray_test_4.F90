!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encode x, y, z rank-1 arrays as one VTK DataArray
!
! EncodeVTKDataArray(x, y, z, fmt) interleaves the three arrays point
! by point: x(1), y(1), z(1), x(2), y(2), z(2), ...
! This is the layout of the Points DataArray of a VTK file.
!
! - fmt="ASCII": the values as text, separated by blanks.
! - fmt="BINARY": base64 code of a 4-byte header (the number of data
!   bytes of x, y and z together) followed by the interleaved values.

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

! Test 1: real coordinates, ASCII
BLOCK
  REAL(DFP) :: x(2), y(2), z(2), v(6)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = [1.0_DFP, 4.0_DFP]
  y = [2.0_DFP, 5.0_DFP]
  z = [3.0_DFP, 6.0_DFP]
  ans = EncodeVTKDataArray(x=x, y=y, z=z, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) v
  CALL OK(ios .EQ. 0, "xyz rank1 real ASCII: text can be read")
  CALL OK(ALL(ABS(v - [1.0_DFP, 2.0_DFP, 3.0_DFP, &
                       4.0_DFP, 5.0_DFP, 6.0_DFP]) .LT. tol), &
          "xyz rank1 real ASCII: values point by point")
END BLOCK

! Test 2: real coordinates, ASCII, a point starts with a negative x
! The z of a point must be separated from the x of the next point.
BLOCK
  REAL(DFP) :: x(2), y(2), z(2), v(6)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = [1.0_DFP, -4.0_DFP]
  y = [2.0_DFP, 5.0_DFP]
  z = [3.0_DFP, 6.0_DFP]
  ans = EncodeVTKDataArray(x=x, y=y, z=z, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) v
  CALL OK(ios .EQ. 0, "xyz rank1 real ASCII negative: text can be read")
  CALL OK(ALL(ABS(v - [1.0_DFP, 2.0_DFP, 3.0_DFP, &
                       -4.0_DFP, 5.0_DFP, 6.0_DFP]) .LT. tol), &
          "xyz rank1 real ASCII negative: values")
END BLOCK

! Test 3: integer coordinates, ASCII
BLOCK
  INTEGER(I4B) :: x(2), y(2), z(2), v(6)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = [1, -4]
  y = [2, 5]
  z = [3, 0]
  ans = EncodeVTKDataArray(x=x, y=y, z=z, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) v
  CALL OK(ios .EQ. 0, "xyz rank1 int ASCII: text can be read")
  CALL OK(ALL(v .EQ. [1, 2, 3, -4, 5, 0]), "xyz rank1 int ASCII: values")
END BLOCK

! Test 4: real coordinates, BINARY
BLOCK
  REAL(DFP) :: x(2), y(2), z(2), v(6)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(INT32) :: header
  x = [1.0_DFP, -4.0_DFP]
  y = [2.0_DFP, 5.0_DFP]
  z = [3.0_DFP, 6.5_DFP]
  ans = EncodeVTKDataArray(x=x, y=y, z=z, fmt="BINARY")
  CALL DecodeReal(code=ans, header=header, vals=v)
  CALL OK(header .EQ. 6 * STORAGE_SIZE(x) / 8, &
          "xyz rank1 real BINARY: header is the number of data bytes")
  CALL OK(ALL(v .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP, &
                      -4.0_DFP, 5.0_DFP, 6.5_DFP]), &
          "xyz rank1 real BINARY: values point by point")
END BLOCK

! Test 5: integer coordinates, BINARY
BLOCK
  INTEGER(I4B) :: x(2), y(2), z(2), v(6)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(INT32) :: header
  x = [1, -4]
  y = [2, 5]
  z = [3, 0]
  ans = EncodeVTKDataArray(x=x, y=y, z=z, fmt="BINARY")
  CALL DecodeInt(code=ans, header=header, vals=v)
  CALL OK(header .EQ. 6 * STORAGE_SIZE(x) / 8, &
          "xyz rank1 int BINARY: header is the number of data bytes")
  CALL OK(ALL(v .EQ. [1, 2, 3, -4, 5, 0]), "xyz rank1 int BINARY: values")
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
