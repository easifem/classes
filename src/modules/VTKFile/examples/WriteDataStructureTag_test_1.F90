!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: The data structure tag written by WriteDataStructureTag
!
! InitiateVTKFile calls WriteDataStructureTag. PolyData gets a tag
! without attributes. RectilinearGrid gets WholeExtent. A parallel
! unstructured grid also gets a PPoints element; its PDataArray
! type is meshdataFormat.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: PARALLEL_VTK_UNSTRUCTUREDGRID
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_POLYDATA
USE VTKFile_Class, ONLY: VTK_RECTILINEARGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = "./WriteDataStructureTag_test_1a.vtp"
CHARACTER(*), PARAMETER :: file2 = "./WriteDataStructureTag_test_1b.vtr"
CHARACTER(*), PARAMETER :: file3 = &
                           "./WriteDataStructureTag_test_1c.pvtu"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: PolyData has a tag without attributes
BLOCK
  CALL obj%InitiateVTKFile(filename=file1, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=VTK_POLYDATA)
  CALL obj%CLOSE()
  CALL OK(GetLine(file1, FindLine(file1, '<PolyData')) .EQ. &
          '<PolyData>', "WriteDataStructureTag: <PolyData>")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 2: RectilinearGrid has the WholeExtent attribute
BLOCK
  INTEGER(I4B) :: n, ext(6)
  CHARACTER(256) :: aval

  CALL obj%InitiateVTKFile(filename=file2, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=VTK_RECTILINEARGRID, &
                           WholeExtent=[1, 3, 1, 2, 0, 0])
  CALL obj%CLOSE()
  n = FindLine(file2, '<RectilinearGrid ')
  CALL OK(n .GT. 0, "WriteDataStructureTag: <RectilinearGrid>")
  aval = AttrValue(GetLine(file2, n), "WholeExtent")
  READ (aval, *) ext
  CALL OK(ALL(ext .EQ. [1, 3, 1, 2, 0, 0]), &
          "WriteDataStructureTag: WholeExtent of RectilinearGrid")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 3: PUnstructuredGrid has a PPoints element
BLOCK
  INTEGER(I4B) :: n0, n1, n2, n3
  CHARACTER(4096) :: aline

  CALL obj%InitiateVTKFile(filename=file3, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType= &
                           PARALLEL_VTK_UNSTRUCTUREDGRID, &
                           meshdataFormat="Float64")
  CALL obj%CLOSE()
  n0 = FindLine(file3, '<PUnstructuredGrid ')
  n1 = FindLine(file3, '<PPoints>')
  n2 = FindLine(file3, '<PDataArray ')
  n3 = FindLine(file3, '</PPoints>')
  CALL OK(n0 .GT. 0, "WriteDataStructureTag: <PUnstructuredGrid>")
  CALL OK(n1 .GT. n0 .AND. n2 .GT. n1 .AND. n3 .GT. n2, &
          "WriteDataStructureTag: PPoints element")
  aline = GetLine(file3, n2)
  CALL OK(AttrValue(aline, "type") .EQ. "Float64", &
          "WriteDataStructureTag: PDataArray type")
  CALL OK(AttrValue(aline, "Name") .EQ. "Points", &
          "WriteDataStructureTag: PDataArray Name")
  CALL OK(AttrValue(aline, "NumberOfComponents") .EQ. "3", &
          "WriteDataStructureTag: PDataArray NumberOfComponents")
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

! Return the value of attribute name in aline, without the quotes
! and without leading or trailing blanks.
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
