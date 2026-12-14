!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Scatter plot of points with several data sets
!
! These overloads of Scatter3D write the points as VTK PolyData (.vtp)
! in binary format, with one scalar DataArray per data set. The data
! set in column j gets the name label followed by j, e.g. "u1", "u2".
!
! - Scatter3D(x, y, z, label, filename) with z(:, :): the points are
!   (x, y, z(:, 1)), and each column of z is one data set.
! - Scatter3D(x, y, z, w, label, filename) with w(:, :): the points
!   are (x, y, z), and each column of w is one data set.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKPlot_Class, ONLY: VTKPlot_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "./Scatter3D_test_2.vtp"
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: y(3) = [0.0_DFP, 0.5_DFP, 1.0_DFP]
TYPE(VTKPlot_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate()

! Test 1: Scatter3D(x, y, z, label, filename) with z(:, :)
BLOCK
  REAL(DFP) :: z(3, 2)

  z(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  z(:, 2) = [4.0_DFP, 5.0_DFP, 6.0_DFP]
  CALL obj%Scatter3D(x=x, y=y, z=z, label="u", filename=outFile)
  CALL CheckFile(outFile, ["u1", "u2"], "Scatter3D(x, y, z(:,:))")
  CALL DeleteFile(outFile)
END BLOCK

! Test 2: Scatter3D(x, y, z, w, label, filename) with w(:, :)
BLOCK
  REAL(DFP) :: w(3, 2)

  w(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  w(:, 2) = [4.0_DFP, 5.0_DFP, 6.0_DFP]
  CALL obj%Scatter3D(x=x, y=y, z=0 * x, w=w, label="w", filename=outFile)
  CALL CheckFile(outFile, ["w1", "w2"], "Scatter3D(x, y, z, w(:,:))")
  CALL DeleteFile(outFile)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Check NumberOfPoints and one scalar DataArray per name in PointData.
SUBROUTINE CheckFile(fname, names, label)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: names(:)
  !! expected names of the data arrays
  CHARACTER(*), INTENT(IN) :: label
  !! label of the checks
  INTEGER(I4B) :: n, n0, n2, ii

  n = FindLine(fname, '<Piece ')
  CALL OK(AttrValue(GetLine(fname, n), "NumberOfPoints") .EQ. "3", &
          label//": NumberOfPoints")
  n0 = FindLine(fname, '<PointData')
  n2 = FindLine(fname, '</PointData>')
  CALL OK(n0 .GT. 0 .AND. n2 .GT. n0, label//": PointData element")
  DO ii = 1, SIZE(names)
    n = FindLine(fname, 'Name="'//TRIM(names(ii))//'"')
    CALL OK(n .GT. n0 .AND. n .LT. n2, &
            label//": DataArray "//TRIM(names(ii)))
    CALL OK(AttrValue(GetLine(fname, n), "NumberOfComponents") .EQ. &
            "1", label//": NumberOfComponents of "//TRIM(names(ii)))
  END DO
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
