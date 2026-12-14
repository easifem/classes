!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plot a structured grid with named point data
!
! These overloads of Plot write point data next to the coordinates.
! Each data set becomes one DataArray in the PointData element, with
! one component and the given label as its Name.
!
! - Plot(x, y, z, w, label, filename): x(:), y(:), z(:) are grid
!   vectors, w(:) holds one value per grid point
! - Plot(x, y, z, w, label, filename): x, y, z are rank 3, w(:, :)
!   holds one data set per column, label(:) is a String array
! - Plot(x, y, w, label, filename): x, y and w are rank 2
! - Plot(x, y, w, label, filename): x, y are rank 2, w(:, :) holds one
!   data set per column, label(:) is a String array
! - Plot(x, y, w, label, filename): x, y are rank 2, w(:, :, :) holds
!   one data set per w(:, :, i)
! - Plot(x, y, z, w, label, filename): x, y, z and w are rank 3
! - Plot(x, y, z, w, label, filename): x, y, z are rank 3, w is rank 4

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKPlot_Class, ONLY: VTKPlot_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile ="./Plot_test_2.vts"
TYPE(VTKPlot_) :: obj
REAL(DFP) :: x2(3, 2), y2(3, 2)
REAL(DFP) :: x3(3, 2, 2), y3(3, 2, 2), z3(3, 2, 2)

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate()

! Grid: 3 x 2 points in 2D, 3 x 2 x 2 points in 3D
BLOCK
  INTEGER(I4B) :: i1, j1, k1

  DO j1 = 1, 2
    DO i1 = 1, 3
      x2(i1, j1) = REAL(i1 - 1, DFP)
      y2(i1, j1) = REAL(j1 - 1, DFP)
    END DO
  END DO

  DO k1 = 1, 2
    x3(:, :, k1) = x2
    y3(:, :, k1) = y2
    z3(:, :, k1) = REAL(k1 - 1, DFP)
  END DO
END BLOCK

! Test 1: grid vectors and one data set w(:)
BLOCK
  REAL(DFP) :: w(12)

  w = 1.0_DFP
  CALL obj%Plot(x=[0.0_DFP, 1.0_DFP, 2.0_DFP], y=[0.0_DFP, 1.0_DFP], &
                z=[0.0_DFP, 1.0_DFP], w=w, label="u", filename=outFile)
  CALL CheckGrid(outFile, [0, 2, 0, 1, 0, 1], "Plot(x(:), ..., w(:))")
  CALL CheckData(outFile, ["u"], "Plot(x(:), ..., w(:))")
  CALL DeleteFile(outFile)
END BLOCK

! Test 2: rank 3 grid and two data sets in the columns of w(:, :)
BLOCK
  REAL(DFP) :: w(12, 2)

  w = 1.0_DFP
  CALL obj%Plot(x=x3, y=y3, z=z3, w=w, &
                label=[String("u"), String("v")], filename=outFile)
  CALL CheckGrid(outFile, [0, 2, 0, 1, 0, 1], "Plot(x(:,:,:), ..., w(:,:))")
  CALL CheckData(outFile, ["u", "v"], "Plot(x(:,:,:), ..., w(:,:))")
  CALL DeleteFile(outFile)
END BLOCK

! Test 3: rank 2 grid and one data set w(:, :)
BLOCK
  CALL obj%Plot(x=x2, y=y2, w=x2 + y2, label="u", filename=outFile)
  CALL CheckGrid(outFile, [0, 2, 0, 1, 0, 0], "Plot(x(:,:), y, w(:,:))")
  CALL CheckData(outFile, ["u"], "Plot(x(:,:), y, w(:,:))")
  CALL DeleteFile(outFile)
END BLOCK

! Test 4: rank 2 grid and two data sets in the columns of w(:, :)
BLOCK
  REAL(DFP) :: w(6, 2)

  w = 1.0_DFP
  CALL obj%Plot(x=x2, y=y2, w=w, label=[String("u"), String("v")], &
                filename=outFile)
  CALL CheckGrid(outFile, [0, 2, 0, 1, 0, 0], "Plot(x(:,:), y, w, label(:))")
  CALL CheckData(outFile, ["u", "v"], "Plot(x(:,:), y, w, label(:))")
  CALL DeleteFile(outFile)
END BLOCK

! Test 5: rank 2 grid and two data sets w(:, :, 1) and w(:, :, 2)
BLOCK
  REAL(DFP) :: w(3, 2, 2)

  w(:, :, 1) = x2
  w(:, :, 2) = y2
  CALL obj%Plot(x=x2, y=y2, w=w, label=[String("u"), String("v")], &
                filename=outFile)
  CALL CheckGrid(outFile, [0, 2, 0, 1, 0, 0], "Plot(x(:,:), y, w(:,:,:))")
  CALL CheckData(outFile, ["u", "v"], "Plot(x(:,:), y, w(:,:,:))")
  CALL DeleteFile(outFile)
END BLOCK

! Test 6: rank 3 grid and one data set w(:, :, :)
BLOCK
  CALL obj%Plot(x=x3, y=y3, z=z3, w=x3 + z3, label="u", filename=outFile)
  CALL CheckGrid(outFile, [0, 2, 0, 1, 0, 1], &
                 "Plot(x(:,:,:), ..., w(:,:,:))")
  CALL CheckData(outFile, ["u"], "Plot(x(:,:,:), ..., w(:,:,:))")
  CALL DeleteFile(outFile)
END BLOCK

! Test 7: rank 3 grid and two data sets w(:, :, :, 1) and w(:, :, :, 2)
BLOCK
  REAL(DFP) :: w(3, 2, 2, 2)

  w(:, :, :, 1) = x3
  w(:, :, :, 2) = z3
  CALL obj%Plot(x=x3, y=y3, z=z3, w=w, &
                label=[String("u"), String("v")], filename=outFile)
  CALL CheckGrid(outFile, [0, 2, 0, 1, 0, 1], &
                 "Plot(x(:,:,:), ..., w(:,:,:,:))")
  CALL CheckData(outFile, ["u", "v"], "Plot(x(:,:,:), ..., w(:,:,:,:))")
  CALL DeleteFile(outFile)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Check the StructuredGrid tag and its WholeExtent.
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
END SUBROUTINE CheckGrid

! Check that each name has a one-component DataArray in PointData.
SUBROUTINE CheckData(fname, names, label)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: names(:)
  !! expected names of the data arrays
  CHARACTER(*), INTENT(IN) :: label
  !! label of the checks
  INTEGER(I4B) :: n0, n1, n2, ii

  n0 = FindLine(fname, '<PointData')
  n2 = FindLine(fname, '</PointData>')
  CALL OK(n0 .GT. 0 .AND. n2 .GT. n0, label//": PointData element")
  DO ii = 1, SIZE(names)
    n1 = FindLine(fname, 'Name="'//TRIM(names(ii))//'"')
    CALL OK(n1 .GT. n0 .AND. n1 .LT. n2, &
            label//": DataArray "//TRIM(names(ii)))
    CALL OK(AttrValue(GetLine(fname, n1), "NumberOfComponents") .EQ. &
            "1", label//": NumberOfComponents of "//TRIM(names(ii)))
  END DO
END SUBROUTINE CheckData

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
