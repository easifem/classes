!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: EncodeVTKDataArray gives an empty ASCII text for an empty array
!
! An array is empty when one of its extents is zero. The other extents
! can be positive, as in x(0, 3). EncodeVTKDataArray(x, fmt="ASCII")
! then has no value to write, and the text has length zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKDataArrayEncoder, ONLY: EncodeVTKDataArray
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: rank-2 arrays, the first extent is zero
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  INTEGER(I4B), ALLOCATABLE :: ix(:, :)
  ALLOCATE (x(0, 3), ix(0, 3))
  CALL OK(LEN(EncodeVTKDataArray(x=x, fmt="ASCII")) .EQ. 0, &
          "rank2 real x(0, 3): empty text")
  CALL OK(LEN(EncodeVTKDataArray(x=ix, fmt="ASCII")) .EQ. 0, &
          "rank2 int x(0, 3): empty text")
END BLOCK

! Test 2: rank-3 arrays, the first extent is zero
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :, :)
  INTEGER(I4B), ALLOCATABLE :: ix(:, :, :)
  ALLOCATE (x(0, 2, 2), ix(0, 2, 2))
  CALL OK(LEN(EncodeVTKDataArray(x=x, fmt="ASCII")) .EQ. 0, &
          "rank3 real x(0, 2, 2): empty text")
  CALL OK(LEN(EncodeVTKDataArray(x=ix, fmt="ASCII")) .EQ. 0, &
          "rank3 int x(0, 2, 2): empty text")
END BLOCK

! Test 3: rank-4 arrays, the first extent is zero
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :, :, :)
  INTEGER(I4B), ALLOCATABLE :: ix(:, :, :, :)
  ALLOCATE (x(0, 2, 1, 2), ix(0, 2, 1, 2))
  CALL OK(LEN(EncodeVTKDataArray(x=x, fmt="ASCII")) .EQ. 0, &
          "rank4 real x(0, 2, 1, 2): empty text")
  CALL OK(LEN(EncodeVTKDataArray(x=ix, fmt="ASCII")) .EQ. 0, &
          "rank4 int x(0, 2, 1, 2): empty text")
END BLOCK

! Test 4: rank-2 array, the last extent is zero
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  ALLOCATE (x(3, 0))
  CALL OK(LEN(EncodeVTKDataArray(x=x, fmt="ASCII")) .EQ. 0, &
          "rank2 real x(3, 0): empty text")
END BLOCK

END PROGRAM main
