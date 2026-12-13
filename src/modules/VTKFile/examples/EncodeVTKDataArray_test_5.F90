!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encode x, y, z rank-2 and rank-3 arrays as one VTK DataArray
!
! EncodeVTKDataArray(x, y, z, fmt) with rank-2 or rank-3 arrays (for
! example the coordinates of a structured grid) takes the points in
! array element order (first index fastest) and writes x, y, z of each
! point one after the other.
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
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

! Test 1: rank-2 real coordinates, ASCII
BLOCK
  REAL(DFP) :: x(2, 2), y(2, 2), z(2, 2), v(12)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  x = RESHAPE([(REAL(ii, DFP), ii=1, 4)], [2, 2])
  y = 10.0_DFP + x
  z = 20.0_DFP + x
  ans = EncodeVTKDataArray(x=x, y=y, z=z, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) v
  CALL OK(ios .EQ. 0, "xyz rank2 real ASCII: text can be read")
  CALL OK(ALL(ABS(v - Interleave(x, y, z)) .LT. tol), &
          "xyz rank2 real ASCII: values point by point")
END BLOCK

! Test 2: rank-2 integer coordinates, ASCII and BINARY
BLOCK
  INTEGER(I4B) :: x(2, 2), y(2, 2), z(2, 2), v(12), ref(12)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  INTEGER(INT32) :: header
  x = RESHAPE([1, -2, 3, 0], [2, 2])
  y = 10 + x
  z = -20 + x
  ref = NINT(Interleave(REAL(x, DFP), REAL(y, DFP), REAL(z, DFP)))

  ans = EncodeVTKDataArray(x=x, y=y, z=z, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) v
  CALL OK(ios .EQ. 0, "xyz rank2 int ASCII: text can be read")
  CALL OK(ALL(v .EQ. ref), "xyz rank2 int ASCII: values")

  ans = EncodeVTKDataArray(x=x, y=y, z=z, fmt="BINARY")
  CALL DecodeInt(code=ans, header=header, vals=v)
  CALL OK(header .EQ. 12 * STORAGE_SIZE(x) / 8, &
          "xyz rank2 int BINARY: header is the number of data bytes")
  CALL OK(ALL(v .EQ. ref), "xyz rank2 int BINARY: values")
END BLOCK

! Test 3: rank-2 real coordinates, BINARY
BLOCK
  REAL(DFP) :: x(2, 2), y(2, 2), z(2, 2), v(12)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(INT32) :: header
  x = RESHAPE([(REAL(ii, DFP) - 2.5_DFP, ii=1, 4)], [2, 2])
  y = 10.0_DFP + x
  z = -20.0_DFP + x
  ans = EncodeVTKDataArray(x=x, y=y, z=z, fmt="BINARY")
  CALL DecodeReal(code=ans, header=header, vals=v)
  CALL OK(header .EQ. 12 * STORAGE_SIZE(x) / 8, &
          "xyz rank2 real BINARY: header is the number of data bytes")
  CALL OK(ALL(v .EQ. Interleave(x, y, z)), &
          "xyz rank2 real BINARY: values point by point")
END BLOCK

! Test 4: rank-3 real coordinates, ASCII and BINARY
BLOCK
  REAL(DFP) :: x(2, 1, 2), y(2, 1, 2), z(2, 1, 2), v(12)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  INTEGER(INT32) :: header
  x = RESHAPE([(REAL(ii, DFP), ii=1, 4)], [2, 1, 2])
  y = 10.0_DFP + x
  z = 20.0_DFP + x

  ans = EncodeVTKDataArray(x=x, y=y, z=z, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) v
  CALL OK(ios .EQ. 0, "xyz rank3 real ASCII: text can be read")
  CALL OK(ALL(ABS(v - Interleave(RESHAPE(x, [2, 2]), RESHAPE(y, [2, 2]), &
                                 RESHAPE(z, [2, 2]))) .LT. tol), &
          "xyz rank3 real ASCII: values point by point")

  ans = EncodeVTKDataArray(x=x, y=y, z=z, fmt="BINARY")
  CALL DecodeReal(code=ans, header=header, vals=v)
  CALL OK(header .EQ. 12 * STORAGE_SIZE(x) / 8, &
          "xyz rank3 real BINARY: header is the number of data bytes")
  CALL OK(ALL(v .EQ. Interleave(RESHAPE(x, [2, 2]), RESHAPE(y, [2, 2]), &
                                RESHAPE(z, [2, 2]))), &
          "xyz rank3 real BINARY: values point by point")
END BLOCK

! Test 5: rank-3 integer coordinates, ASCII and BINARY
BLOCK
  INTEGER(I4B) :: x(1, 2, 2), y(1, 2, 2), z(1, 2, 2), v(12), ref(12)
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: ios
  INTEGER(INT32) :: header
  x = RESHAPE([1, -2, 3, 0], [1, 2, 2])
  y = 10 + x
  z = -20 + x
  ref = NINT(Interleave(REAL(RESHAPE(x, [2, 2]), DFP), &
                        REAL(RESHAPE(y, [2, 2]), DFP), &
                        REAL(RESHAPE(z, [2, 2]), DFP)))

  ans = EncodeVTKDataArray(x=x, y=y, z=z, fmt="ASCII")
  READ (ans, *, IOSTAT=ios) v
  CALL OK(ios .EQ. 0, "xyz rank3 int ASCII: text can be read")
  CALL OK(ALL(v .EQ. ref), "xyz rank3 int ASCII: values")

  ans = EncodeVTKDataArray(x=x, y=y, z=z, fmt="BINARY")
  CALL DecodeInt(code=ans, header=header, vals=v)
  CALL OK(header .EQ. 12 * STORAGE_SIZE(x) / 8, &
          "xyz rank3 int BINARY: header is the number of data bytes")
  CALL OK(ALL(v .EQ. ref), "xyz rank3 int BINARY: values")
END BLOCK

CONTAINS

! Expected layout: x, y, z of each point, points in element order
FUNCTION Interleave(x, y, z) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:, :), y(:, :), z(:, :)
  REAL(DFP) :: ans(3 * SIZE(x))
  INTEGER(I4B) :: i, j, k
  k = 0
  DO j = 1, SIZE(x, 2)
    DO i = 1, SIZE(x, 1)
      ans(k + 1:k + 3) = [x(i, j), y(i, j), z(i, j)]
      k = k + 3
    END DO
  END DO
END FUNCTION Interleave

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
