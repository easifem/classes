!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a VTKFile for structured data sets
!
! For a structured data set, InitiateVTKFile needs WholeExtent. The
! data structure tag then carries the WholeExtent attribute. For
! ImageData it also carries Origin and Spacing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_IMAGEDATA
USE VTKFile_Class, ONLY: VTK_STRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = "./InitiateVTKFile_test_2a.vts"
CHARACTER(*), PARAMETER :: file2 = "./InitiateVTKFile_test_2b.vti"
TYPE(VTKFile_) :: obj
CHARACTER(256) :: aval

CALL e%SetQuietMode(math%yes)

! Test 1: StructuredGrid writes WholeExtent
BLOCK
  INTEGER(I4B) :: n, ext(6)
  CHARACTER(4096) :: aline

  CALL obj%InitiateVTKFile(filename=file1, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=VTK_STRUCTUREDGRID, &
                           WholeExtent=[0, 2, 0, 3, 0, 1])
  CALL obj%CLOSE()

  n = FindLine(file1, '<StructuredGrid ')
  CALL OK(n .GT. 0, "InitiateVTKFile: StructuredGrid tag")

  aline = GetLine(file1, n)
  aval = AttrValue(aline, "WholeExtent")
  READ (aval, *) ext
  CALL OK(ALL(ext .EQ. [0, 2, 0, 3, 0, 1]), &
          "InitiateVTKFile: WholeExtent of StructuredGrid")

  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 2: ImageData writes WholeExtent, Origin and Spacing
BLOCK
  INTEGER(I4B) :: n, ext(6)
  REAL(DFP) :: origin(3), spacing(3)
  REAL(DFP), PARAMETER :: origin0(3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  REAL(DFP), PARAMETER :: spacing0(3) = [2.0_DFP, 2.0_DFP, 1.0_DFP]
  REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
  CHARACTER(4096) :: aline

  CALL obj%InitiateVTKFile(filename=file2, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=VTK_IMAGEDATA, &
                           WholeExtent=[0, 4, 0, 4, 0, 0], &
                           origin=origin0, spacing=spacing0)
  CALL obj%CLOSE()

  n = FindLine(file2, '<ImageData ')
  CALL OK(n .GT. 0, "InitiateVTKFile: ImageData tag")

  aline = GetLine(file2, n)
  aval = AttrValue(aline, "WholeExtent")
  READ (aval, *) ext
  aval = AttrValue(aline, "Origin")
  READ (aval, *) origin
  aval = AttrValue(aline, "Spacing")
  READ (aval, *) spacing
  CALL OK(ALL(ext .EQ. [0, 4, 0, 4, 0, 0]), &
          "InitiateVTKFile: WholeExtent of ImageData")
  CALL OK(ALL(ABS(origin - origin0) .LT. tol), "InitiateVTKFile: Origin")
  CALL OK(ALL(ABS(spacing - spacing0) .LT. tol), &
          "InitiateVTKFile: Spacing")

  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

CONTAINS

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
  ans = aline(i1:i1 + i2 - 2)
END FUNCTION AttrValue

END PROGRAM main
