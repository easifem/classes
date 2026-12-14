!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plot a function on a structured grid
!
! These overloads of Plot evaluate a function f at each grid point and
! write the values as a DataArray named "f" in the PointData element.
! f is a procedure pointer with the interface iface_SpaceFunction; it
! gets the point coordinates [x, y, z].
!
! - Plot(x, y, f, filename) with grid vectors x(:) and y(:)
! - Plot(x, y, f, filename) with grid arrays x(:, :) and y(:, :)
! - Plot(x, y, z, f, filename) with grid arrays x(:, :, :), ...

PROGRAM main
USE BaseType, ONLY: iface_SpaceFunction
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKPlot_Class, ONLY: VTKPlot_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile ="./Plot_test_3.vts"
TYPE(VTKPlot_) :: obj
PROCEDURE(iface_SpaceFunction), POINTER :: f => NULL()

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate()
f => MyFunc

! Test 1: grid vectors x(:) and y(:)
BLOCK
  CALL obj%Plot(x=[0.0_DFP, 1.0_DFP, 2.0_DFP], y=[0.0_DFP, 1.0_DFP], &
                f=f, filename=outFile)
  CALL CheckFile(outFile, [0, 2, 0, 1, 0, 0], "Plot(x(:), y(:), f)")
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
  CALL obj%Plot(x=x, y=y, f=f, filename=outFile)
  CALL CheckFile(outFile, [0, 2, 0, 1, 0, 0], "Plot(x(:,:), y(:,:), f)")
  CALL DeleteFile(outFile)
END BLOCK

! Test 3: grid arrays x(:, :, :), y(:, :, :) and z(:, :, :)
BLOCK
  REAL(DFP) :: x(2, 2, 2), y(2, 2, 2), z(2, 2, 2)
  INTEGER(I4B) :: ii, jj, kk

  DO kk = 1, 2
    DO jj = 1, 2
      DO ii = 1, 2
        x(ii, jj, kk) = REAL(ii - 1, DFP)
        y(ii, jj, kk) = REAL(jj - 1, DFP)
        z(ii, jj, kk) = REAL(kk - 1, DFP)
      END DO
    END DO
  END DO
  CALL obj%Plot(x=x, y=y, z=z, f=f, filename=outFile)
  CALL CheckFile(outFile, [0, 1, 0, 1, 0, 1], "Plot(x(:,:,:), ..., f)")
  CALL DeleteFile(outFile)
END BLOCK

f => NULL()
CALL obj%DEALLOCATE()

CONTAINS

! The function to plot.
PURE FUNCTION MyFunc(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:)
  !! coordinates of the point
  REAL(DFP) :: ans
  !! value of the function
  ans = x(1) + 2.0_DFP * x(2)
END FUNCTION MyFunc

! Check WholeExtent and the one-component DataArray named f.
SUBROUTINE CheckFile(fname, extent, label)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  INTEGER(I4B), INTENT(IN) :: extent(6)
  !! expected WholeExtent
  CHARACTER(*), INTENT(IN) :: label
  !! label of the checks
  INTEGER(I4B) :: n, n0, n2, ext(6)
  CHARACTER(256) :: aval

  n = FindLine(fname, '<StructuredGrid ')
  CALL OK(n .GT. 0, label//": StructuredGrid tag")
  aval = AttrValue(GetLine(fname, n), "WholeExtent")
  READ (aval, *) ext
  CALL OK(ALL(ext .EQ. extent), label//": WholeExtent")

  n0 = FindLine(fname, '<PointData')
  n2 = FindLine(fname, '</PointData>')
  n = FindLine(fname, 'Name="f"')
  CALL OK(n .GT. n0 .AND. n .LT. n2 .AND. n0 .GT. 0, &
          label//": DataArray f in PointData")
  CALL OK(AttrValue(GetLine(fname, n), "NumberOfComponents") .EQ. "1", &
          label//": NumberOfComponents of f")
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
