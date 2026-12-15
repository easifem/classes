!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: ASCII DataArray text has a blank after every value
!
! EncodeVTKDataArray(x, fmt="ASCII") writes a blank after every value.
! A negative real and an integer with many digits fill the whole width
! of their format, so only this blank separates them from the next or
! the previous value.
!
! Each check reads the text back with a list-directed READ.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKDataArrayEncoder, ONLY: EncodeVTKDataArray
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-5_DFP
REAL(DFP), PARAMETER :: vals(8) = &
                        [-1.0_DFP, -2.0_DFP, -3.0_DFP, -4.0_DFP, &
                         -5.0_DFP, -6.0_DFP, -7.0_DFP, -8.0_DFP]

CALL e%SetQuietMode(math%yes)

! Test 1: rank-3 negative real values
BLOCK
  REAL(DFP) :: x(2, 2, 2)
  x = RESHAPE(vals, [2, 2, 2])
  CALL CheckReal(code=EncodeVTKDataArray(x=x, fmt="ASCII"), &
                 ref=vals, msg="rank3 real ASCII negative")
END BLOCK

! Test 2: rank-4 negative real values
BLOCK
  REAL(DFP) :: x(2, 1, 2, 2)
  x = RESHAPE(vals, [2, 1, 2, 2])
  CALL CheckReal(code=EncodeVTKDataArray(x=x, fmt="ASCII"), &
                 ref=vals, msg="rank4 real ASCII negative")
END BLOCK

! Test 3: rank-2 coordinates, all negative
BLOCK
  REAL(DFP) :: x(2, 1), y(2, 1), z(2, 1)
  x = RESHAPE(vals([1, 4]), [2, 1])
  y = RESHAPE(vals([2, 5]), [2, 1])
  z = RESHAPE(vals([3, 6]), [2, 1])
  CALL CheckReal(code=EncodeVTKDataArray(x=x, y=y, z=z, fmt="ASCII"), &
                 ref=vals(1:6), msg="xyz rank2 real ASCII negative")
END BLOCK

! Test 4: rank-3 coordinates, all negative
BLOCK
  REAL(DFP) :: x(1, 1, 2), y(1, 1, 2), z(1, 1, 2)
  x = RESHAPE(vals([1, 4]), [1, 1, 2])
  y = RESHAPE(vals([2, 5]), [1, 1, 2])
  z = RESHAPE(vals([3, 6]), [1, 1, 2])
  CALL CheckReal(code=EncodeVTKDataArray(x=x, y=y, z=z, fmt="ASCII"), &
                 ref=vals(1:6), msg="xyz rank3 real ASCII negative")
END BLOCK

! Test 5: negative integers with ten digits
BLOCK
  INTEGER(I4B) :: x(3), y(3)
  CHARACTER(:), ALLOCATABLE :: ans
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: ios
  x = [-1234567890, 5, -1234567891]
  y = 0
  ans = EncodeVTKDataArray(x=x, fmt="ASCII")
  READ (ans, *, IOSTAT=ios, IOMSG=iomsg) y
  CALL OK(ios .EQ. 0, "rank1 int ASCII ten digits: text can be read")
  CALL OK(ALL(y .EQ. x), "rank1 int ASCII ten digits: values")
END BLOCK

CONTAINS

! Read the text back and compare the values with ref
SUBROUTINE CheckReal(code, ref, msg)
  CHARACTER(*), INTENT(IN) :: code
  REAL(DFP), INTENT(IN) :: ref(:)
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP) :: y(SIZE(ref))
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: ios
  y = 0.0_DFP
  READ (code, *, IOSTAT=ios, IOMSG=iomsg) y
  CALL OK(ios .EQ. 0, msg//": text can be read")
  CALL OK(ALL(ABS(y - ref) .LT. tol), msg//": values")
END SUBROUTINE CheckReal

END PROGRAM main
