!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Scatter plot of points with Scatter3D
!
! Scatter3D writes the points as VTK PolyData (.vtp) in ASCII format.
!
! - Scatter3D(x, y, z, label, filename) writes the points (x, y, z) and
!   a 3-component DataArray named label with the values (0, 0, z).
! - Scatter3D(x, y, label, filename) is the same with z = 0.
!
! The test reads the coordinates and the data back from the file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKPlot_Class, ONLY: VTKPlot_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "./Scatter3D_test_1.vtp"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: y(3) = [0.0_DFP, 0.5_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: z(3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
TYPE(VTKPlot_) :: obj
CHARACTER(4096) :: buf

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate()

! Test 1: Scatter3D(x, y, z, label, filename)
BLOCK
  REAL(DFP) :: rval(9)
  INTEGER(I4B) :: n

  CALL obj%Scatter3D(x=x, y=y, z=z, label="height", filename=outFile)

  n = FindLine(outFile, '<Piece ')
  CALL OK(AttrValue(GetLine(outFile, n), "NumberOfPoints") .EQ. "3", &
          "Scatter3D(x, y, z): NumberOfPoints")

  n = FindLine(outFile, 'Name="Points"')
  buf = GetLine(outFile, n + 1)
  READ (buf, *) rval
  CALL OK(ALL(ABS(rval - Interleave(x, y, z)) .LT. tol), &
          "Scatter3D(x, y, z): coordinates")

  n = FindLine(outFile, 'Name="height"')
  CALL OK(n .GT. FindLine(outFile, '<PointData'), &
          "Scatter3D(x, y, z): DataArray in PointData")
  CALL OK(AttrValue(GetLine(outFile, n), "NumberOfComponents") .EQ. "3", &
          "Scatter3D(x, y, z): NumberOfComponents")
  buf = GetLine(outFile, n + 1)
  READ (buf, *) rval
  CALL OK(ALL(ABS(rval - Interleave(0 * z, 0 * z, z)) .LT. tol), &
          "Scatter3D(x, y, z): data is (0, 0, z)")

  CALL DeleteFile(outFile)
END BLOCK

! Test 2: Scatter3D(x, y, label, filename) puts the points at z = 0
BLOCK
  REAL(DFP) :: rval(9)
  INTEGER(I4B) :: n

  CALL obj%Scatter3D(x=x, y=y, label="height", filename=outFile)

  n = FindLine(outFile, 'Name="Points"')
  buf = GetLine(outFile, n + 1)
  READ (buf, *) rval
  CALL OK(ALL(ABS(rval - Interleave(x, y, 0 * z)) .LT. tol), &
          "Scatter3D(x, y): coordinates")

  n = FindLine(outFile, 'Name="height"')
  buf = GetLine(outFile, n + 1)
  READ (buf, *) rval
  CALL OK(ALL(ABS(rval) .LT. tol), "Scatter3D(x, y): data is zero")

  CALL DeleteFile(outFile)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Return [a(1), b(1), c(1), a(2), b(2), c(2), ...].
PURE FUNCTION Interleave(a, b, c) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  !! first component
  REAL(DFP), INTENT(IN) :: b(:)
  !! second component
  REAL(DFP), INTENT(IN) :: c(:)
  !! third component
  REAL(DFP) :: ans(3 * SIZE(a))
  !! interleaved values
  ans(1::3) = a
  ans(2::3) = b
  ans(3::3) = c
END FUNCTION Interleave

! Delete a file.
SUBROUTINE DeleteFile(fname)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  INTEGER(I4B) :: unitNo

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READWRITE")
  CLOSE (unitNo, STATUS="DELETE")
END SUBROUTINE DeleteFile

! Return the number of the first line that contains key; 0 if none.
FUNCTION FindLine(fname, key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  INTEGER(I4B) :: ans
  !! line number
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat, lineNo

  ans = 0
  lineNo = 0
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    lineNo = lineNo + 1
    IF (INDEX(aline, key) .GT. 0) THEN
      ans = lineNo
      EXIT readLoop
    END IF
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION FindLine

! Return line lineNo of a file, without leading blanks.
FUNCTION GetLine(fname, lineNo) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  INTEGER(I4B), INTENT(IN) :: lineNo
  !! line number
  CHARACTER(4096) :: ans
  !! the line
  INTEGER(I4B) :: unitNo, ii

  ans = ""
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  DO ii = 1, lineNo
    READ (unitNo, "(A)") ans
  END DO
  CLOSE (unitNo)
  ans = ADJUSTL(ans)
END FUNCTION GetLine

! Return the value of attribute name in aline, without the quotes.
FUNCTION AttrValue(aline, name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: aline
  !! a line with a tag
  CHARACTER(*), INTENT(IN) :: name
  !! attribute name
  CHARACTER(256) :: ans
  !! attribute value
  INTEGER(I4B) :: i1, i2

  ans = ""
  i1 = INDEX(aline, " "//name//'="')
  IF (i1 .EQ. 0) RETURN
  i1 = i1 + LEN(name) + 3
  i2 = INDEX(aline(i1:), '"')
  IF (i2 .LE. 1) RETURN
  ans = ADJUSTL(aline(i1:i1 + i2 - 2))
END FUNCTION AttrValue

END PROGRAM main
