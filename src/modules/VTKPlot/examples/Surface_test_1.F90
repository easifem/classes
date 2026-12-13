!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plot the surface z = f(x, y) as a structured grid
!
! Surface evaluates f at each point of a 2D grid and uses the value as
! the z coordinate of the point. The file holds one layer of points
! (WholeExtent ends with "0 0") and no point data.
!
! - Surface(x, y, f, filename) with grid vectors x(:) and y(:)
! - Surface(x, y, f, filename) with grid arrays x(:, :) and y(:, :)
!
! The coordinates are written in binary format, so this test checks
! only the structure of the file.

PROGRAM main
USE BaseType, ONLY: iface_SpaceFunction
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKPlot_Class, ONLY: VTKPlot_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile ="./Surface_test_1.vts"
TYPE(VTKPlot_) :: obj
PROCEDURE(iface_SpaceFunction), POINTER :: f => NULL()

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate()
f => MyFunc

! Test 1: grid vectors x(:) and y(:)
BLOCK
  CALL obj%Surface(x=[0.0_DFP, 1.0_DFP, 2.0_DFP], &
                   y=[0.0_DFP, 1.0_DFP], f=f, filename=outFile)
  CALL CheckFile(outFile, [0, 2, 0, 1, 0, 0], "Surface(x(:), y(:), f)")
  CALL DeleteFile(outFile)
END BLOCK

! Test 2: grid arrays x(:, :) and y(:, :)
BLOCK
  REAL(DFP) :: x(3, 2), y(3, 2)
  INTEGER(I4B) :: ii, jj

  DO jj = 1, 2
    DO ii = 1, 3
      x(ii, jj) = REAL(ii - 1, DFP)
      y(ii, jj) = REAL(jj - 1, DFP)
    END DO
  END DO
  CALL obj%Surface(x=x, y=y, f=f, filename=outFile)
  CALL CheckFile(outFile, [0, 2, 0, 1, 0, 0], "Surface(x(:,:), y(:,:), f)")
  CALL DeleteFile(outFile)
END BLOCK

f => NULL()
CALL obj%DEALLOCATE()

CONTAINS

! The height of the surface; it does not use x(3).
PURE FUNCTION MyFunc(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:)
  !! coordinates of the point
  REAL(DFP) :: ans
  !! value of the function
  ans = x(1)**2 + x(2)**2
END FUNCTION MyFunc

! Check WholeExtent, the Points array, and that there is no PointData.
SUBROUTINE CheckFile(fname, extent, label)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  INTEGER(I4B), INTENT(IN) :: extent(6)
  !! expected WholeExtent
  CHARACTER(*), INTENT(IN) :: label
  !! label of the checks
  INTEGER(I4B) :: n, ext(6)
  CHARACTER(256) :: aval

  n = FindLine(fname, '<StructuredGrid ')
  CALL OK(n .GT. 0, label//": StructuredGrid tag")
  aval = AttrValue(GetLine(fname, n), "WholeExtent")
  READ (aval, *) ext
  CALL OK(ALL(ext .EQ. extent), label//": WholeExtent")
  CALL OK(FindLine(fname, 'Name="Points"') .GT. 0, label//": Points")
  CALL OK(FindLine(fname, '<PointData') .EQ. 0, label//": no PointData")
END SUBROUTINE CheckFile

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
