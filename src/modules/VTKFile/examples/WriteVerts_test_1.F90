!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write the vertices of PolyData with WriteVerts
!
! WriteVerts writes a Verts element with two DataArrays:
! connectivity and offsets. Connectivity holds zero-based point
! numbers. Offsets holds the end of each vertex cell in
! connectivity.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_POLYDATA
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteVerts_test_1.vtp"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Three vertex cells, one point each
CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=VTK_POLYDATA)
CALL obj%WriteVerts(connectivity=[0, 1, 2], offsets=[1, 2, 3])
CALL obj%CLOSE()

! Test 1: Verts element with connectivity and offsets
BLOCK
  INTEGER(I4B) :: n0, n1, n2, n3

  n0 = FindLine(filename, '<Verts>')
  n1 = FindLine(filename, 'Name="connectivity"')
  n2 = FindLine(filename, 'Name="offsets"')
  n3 = FindLine(filename, '</Verts>')
  CALL OK(n0 .GT. 0 .AND. n1 .GT. n0 .AND. n2 .GT. n1 .AND. &
          n3 .GT. n2, "WriteVerts: Verts element")
END BLOCK

! Test 2: data of connectivity and offsets
BLOCK
  INTEGER(I4B) :: n, ival(3)
  CHARACTER(4096) :: aline

  n = FindLine(filename, 'Name="connectivity"')
  aline = GetLine(filename, n + 1)
  READ (aline, *) ival
  CALL OK(ALL(ival .EQ. [0, 1, 2]), "WriteVerts: connectivity")
  n = FindLine(filename, 'Name="offsets"')
  aline = GetLine(filename, n + 1)
  READ (aline, *) ival
  CALL OK(ALL(ival .EQ. [1, 2, 3]), "WriteVerts: offsets")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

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

END PROGRAM main
