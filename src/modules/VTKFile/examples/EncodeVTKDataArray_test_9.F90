!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: ASCII DataArray text has no padding
!
! EncodeVTKDataArray(x, fmt="ASCII") writes each value without padding,
! followed by one blank. The text is the same for every rank. The last
! test encodes a large array and reads it back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKDataArrayEncoder, ONLY: EncodeVTKDataArray
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: ix(6) = [1, -20, 300, 0, 5, -6]
CHARACTER(*), PARAMETER :: itext = "1 -20 300 0 5 -6 "

CALL e%SetQuietMode(math%yes)

! Test 1: integers of each rank
CALL CheckText(code=EncodeVTKDataArray(x=ix, fmt="ASCII"), &
               ref=itext, msg="rank1 int ASCII")
CALL CheckText(code=EncodeVTKDataArray(x=RESHAPE(ix, [2, 3]), &
                                       fmt="ASCII"), &
               ref=itext, msg="rank2 int ASCII")
CALL CheckText(code=EncodeVTKDataArray(x=RESHAPE(ix, [1, 2, 3]), &
                                       fmt="ASCII"), &
               ref=itext, msg="rank3 int ASCII")
CALL CheckText(code=EncodeVTKDataArray(x=RESHAPE(ix, [3, 1, 2, 1]), &
                                       fmt="ASCII"), &
               ref=itext, msg="rank4 int ASCII")

! Test 2: integer coordinates, point by point
BLOCK
  INTEGER(I4B) :: x(2), y(2), z(2)
  x = ix([1, 4])
  y = ix([2, 5])
  z = ix([3, 6])
  CALL CheckText(code=EncodeVTKDataArray(x=x, y=y, z=z, fmt="ASCII"), &
                 ref=itext, msg="xyz rank1 int ASCII")
  CALL CheckText(code=EncodeVTKDataArray(x=RESHAPE(x, [2, 1]), &
                                         y=RESHAPE(y, [2, 1]), &
                                         z=RESHAPE(z, [2, 1]), &
                                         fmt="ASCII"), &
                 ref=itext, msg="xyz rank2 int ASCII")
  CALL CheckText(code=EncodeVTKDataArray(x=RESHAPE(x, [1, 1, 2]), &
                                         y=RESHAPE(y, [1, 1, 2]), &
                                         z=RESHAPE(z, [1, 1, 2]), &
                                         fmt="ASCII"), &
                 ref=itext, msg="xyz rank3 int ASCII")
END BLOCK

! Test 3: real values have no leading or double blanks
BLOCK
  CHARACTER(:), ALLOCATABLE :: ans
  ans = EncodeVTKDataArray(x=[1.0_DFP, -2.0_DFP, 3.0_DFP], fmt="ASCII")
  CALL OK(ans(1:1) .NE. " ", "rank1 real ASCII: no leading blank")
  CALL OK(INDEX(ans, "  ") .EQ. 0, "rank1 real ASCII: one blank")
END BLOCK

! Test 4: a large array
BLOCK
  INTEGER(I4B), PARAMETER :: n = 100000
  INTEGER(I4B), ALLOCATABLE :: x(:), y(:)
  CHARACTER(:), ALLOCATABLE :: ans
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: ios, ii
  ALLOCATE (x(n), y(n))
  DO ii = 1, n
    x(ii) = ii - n / 2
  END DO
  y = 0
  ans = EncodeVTKDataArray(x=x, fmt="ASCII")
  READ (ans, *, IOSTAT=ios, IOMSG=iomsg) y
  CALL OK(ios .EQ. 0, "large int ASCII: text can be read")
  CALL OK(ALL(y .EQ. x), "large int ASCII: values")
END BLOCK

CONTAINS

! Compare the text and its length. The comparison of two texts ignores
! trailing blanks.
SUBROUTINE CheckText(code, ref, msg)
  CHARACTER(*), INTENT(IN) :: code
  !! encoded text
  CHARACTER(*), INTENT(IN) :: ref
  !! expected text
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the checks
  CALL OK(code .EQ. ref, msg//": text")
  CALL OK(LEN(code) .EQ. LEN(ref), msg//": length")
END SUBROUTINE CheckText

END PROGRAM main
