!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write the $Elements section of a mesh to a text file
!
! ExportElements(afile) writes the $Elements section: the header line,
! one element block per entity that has elements, then $EndElements. An
! element block is the line "entityDim entityTag elemType numElements"
! followed by one line per element: its number and its nodes. The test
! reads the written lines back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MSHFile_Class, ONLY: MSHFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/square_tri3.msh"
CHARACTER(*), PARAMETER :: outname = "ExportElements_test_1.txt"
TYPE(MSHFile_) :: msh
TYPE(TxtFile_) :: afile
TYPE(String), ALLOCATABLE :: lines(:)

CALL e%SetQuietMode(math%yes)

CALL msh%Initiate(filename=mshname, status="OLD", action="READ")
CALL msh%OPEN()
CALL msh%READ()

CALL afile%Initiate(filename=outname, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL msh%ExportElements(afile=afile)
CALL afile%CLOSE()
CALL afile%DEALLOCATE()

CALL afile%Initiate(filename=outname, status="OLD", action="READ")
CALL afile%OPEN()
CALL afile%ReadLines(val=lines)
CALL afile%DEALLOCATE()

! Test 1: 10 lines: tags, header, 2 blocks with 5 elements
BLOCK
  CALL OK(SIZE(lines) .EQ. 10, "ExportElements: number of lines")
END BLOCK

! Test 2: first line, header line and last line
BLOCK
  IF (SIZE(lines) .EQ. 10) THEN
    CALL OK(TRIM(lines(1)%chars()) .EQ. "$Elements", &
            "ExportElements: $Elements")
    CALL OK(TRIM(lines(2)%chars()) .EQ. "2 5 1 5", &
            "ExportElements: header line")
    CALL OK(TRIM(lines(10)%chars()) .EQ. "$EndElements", &
            "ExportElements: $EndElements")
  END IF
END BLOCK

! Test 3: element block of curve entity 1 (one 2-node line)
BLOCK
  IF (SIZE(lines) .EQ. 10) THEN
    CALL OK(TRIM(lines(3)%chars()) .EQ. "1 1 1 1", &
            "ExportElements: block line of curve 1")
    CALL OK(TRIM(lines(4)%chars()) .EQ. "1 1 2", &
            "ExportElements: element 1")
  END IF
END BLOCK

! Test 4: element block of surface entity 1 (four 3-node triangles)
BLOCK
  IF (SIZE(lines) .EQ. 10) THEN
    CALL OK(TRIM(lines(5)%chars()) .EQ. "2 1 2 4", &
            "ExportElements: block line of surface 1")
    CALL OK(TRIM(lines(6)%chars()) .EQ. "2 1 2 5", &
            "ExportElements: element 2")
    CALL OK(TRIM(lines(9)%chars()) .EQ. "5 4 1 5", &
            "ExportElements: element 5")
  END IF
END BLOCK

CALL msh%DEALLOCATE()

! delete the file written by the test
BLOCK
  INTEGER :: unitno
  OPEN (NEWUNIT=unitno, FILE=outname, STATUS="OLD", &
        ACTION="READWRITE")
  CLOSE (unitno, STATUS="DELETE")
END BLOCK
END PROGRAM main
