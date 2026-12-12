!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write the cells of an unstructured grid with WriteCells
!
! WriteCells writes a Cells element with three DataArrays:
! connectivity, offsets and types. Connectivity holds zero-based
! point numbers. Offsets holds the end of each cell in connectivity.
! Types holds the VTK cell types as INTEGER(INT8), for example 9 for
! a quadrangle and 5 for a triangle.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteCells_test_1.vtu"
TYPE(VTKFile_) :: obj
CHARACTER(4096) :: aval

CALL e%SetQuietMode(math%yes)

! One quadrangle (0, 1, 2, 3) and one triangle (1, 4, 2)
CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)
CALL obj%WriteCells(connectivity=[0, 1, 2, 3, 1, 4, 2], &
                    offsets=[4, 7], types=[9_INT8, 5_INT8])
CALL obj%CLOSE()

! Test 1: Cells element with the three arrays in order
BLOCK
  INTEGER(I4B) :: n0, n1, n2, n3, n4

  n0 = FindLine(filename, '<Cells>')
  n1 = FindLine(filename, 'Name="connectivity"')
  n2 = FindLine(filename, 'Name="offsets"')
  n3 = FindLine(filename, 'Name="types"')
  n4 = FindLine(filename, '</Cells>')
  CALL OK(n0 .GT. 0 .AND. n1 .GT. n0 .AND. n2 .GT. n1 .AND. &
          n3 .GT. n2 .AND. n4 .GT. n3, "WriteCells: Cells element")
END BLOCK

! Test 2: connectivity
BLOCK
  INTEGER(I4B) :: n, ival(7)

  n = FindLine(filename, 'Name="connectivity"')
  aval = GetLine(filename, n + 1)
  READ (aval, *) ival
  CALL OK(ALL(ival .EQ. [0, 1, 2, 3, 1, 4, 2]), &
          "WriteCells: connectivity")
END BLOCK

! Test 3: offsets
BLOCK
  INTEGER(I4B) :: n, ival(2)

  n = FindLine(filename, 'Name="offsets"')
  aval = GetLine(filename, n + 1)
  READ (aval, *) ival
  CALL OK(ALL(ival .EQ. [4, 7]), "WriteCells: offsets")
END BLOCK

! Test 4: types are written as Int8
BLOCK
  INTEGER(I4B) :: n, ival(2)

  n = FindLine(filename, 'Name="types"')
  CALL OK(INDEX(GetLine(filename, n), 'type="Int8"') .GT. 0, &
          "WriteCells: types is Int8")
  aval = GetLine(filename, n + 1)
  READ (aval, *) ival
  CALL OK(ALL(ival .EQ. [9, 5]), "WriteCells: types")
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
