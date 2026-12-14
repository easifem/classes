!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plot a structured grid without point data
!
! Plot writes a VTK structured grid file (.vts). This test calls the
! overloads that take only coordinates:
!
! - Plot(x, y, filename) with grid vectors x(:) and y(:)
! - Plot(x, y, z, filename) with grid vectors x(:), y(:) and z(:)
! - Plot(x, y, filename) with grid arrays x(:, :) and y(:, :)
! - Plot(x, y, z, filename) with grid arrays x(:, :, :), ...
!
! The test reads the WholeExtent of the StructuredGrid tag and checks
! that the file has a Points array and no PointData array.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKPlot_Class, ONLY: VTKPlot_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = "./Plot_test_1a.vts"
CHARACTER(*), PARAMETER :: file2 = "./Plot_test_1b.vts"
CHARACTER(*), PARAMETER :: file3 = "./Plot_test_1c.vts"
CHARACTER(*), PARAMETER :: file4 = "./Plot_test_1d.vts"
TYPE(VTKPlot_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate()

! Test 1: grid vectors x and y, the grid lies in the plane z = 0
BLOCK
  CALL obj%Plot(x=[0.0_DFP, 1.0_DFP, 2.0_DFP], y=[0.0_DFP, 1.0_DFP], &
                filename=file1)
  CALL CheckGrid(file1, [0, 2, 0, 1, 0, 0], "Plot(x(:), y(:))")
  CALL DeleteFile(file1)
END BLOCK

! Test 2: grid vectors x, y and z
BLOCK
  CALL obj%Plot(x=[0.0_DFP, 1.0_DFP, 2.0_DFP], y=[0.0_DFP, 1.0_DFP], &
                z=[0.0_DFP, 0.5_DFP], filename=file2)
  CALL CheckGrid(file2, [0, 2, 0, 1, 0, 1], "Plot(x(:), y(:), z(:))")
  CALL DeleteFile(file2)
END BLOCK

! Test 3: grid arrays x(:, :) and y(:, :)
BLOCK
  REAL(DFP) :: x(3, 2), y(3, 2)
  INTEGER(I4B) :: ii, jj

  DO jj = 1, 2
    DO ii = 1, 3
      x(ii, jj) = REAL(ii - 1, DFP)
      y(ii, jj) = REAL(jj - 1, DFP)
    END DO
  END DO
  CALL obj%Plot(x=x, y=y, filename=file3)
  CALL CheckGrid(file3, [0, 2, 0, 1, 0, 0], "Plot(x(:,:), y(:,:))")
  CALL DeleteFile(file3)
END BLOCK

! Test 4: grid arrays x(:, :, :), y(:, :, :) and z(:, :, :)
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
  CALL obj%Plot(x=x, y=y, z=z, filename=file4)
  CALL CheckGrid(file4, [0, 1, 0, 1, 0, 1], "Plot(x(:,:,:), ...)")
  CALL DeleteFile(file4)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Check WholeExtent, the Points array, and that there is no PointData.
SUBROUTINE CheckGrid(fname, extent, label)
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
END SUBROUTINE CheckGrid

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
