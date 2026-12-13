!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write the $Nodes section of a mesh to a text file
!
! ExportNodes(afile) writes the $Nodes section: the header line, then
! one node block per entity, then $EndNodes. A node block is the line
! "entityDim entityTag 0 numNodes", the node numbers and the
! coordinates. The test reads the written lines back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MSHFile_Class, ONLY: MSHFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/square_tri3.msh"
CHARACTER(*), PARAMETER :: outname = "ExportNodes_test_1.txt"
TYPE(MSHFile_) :: msh
TYPE(TxtFile_) :: afile
TYPE(String), ALLOCATABLE :: lines(:)

CALL e%SetQuietMode(math%yes)

CALL msh%Initiate(filename=mshname, status="OLD", action="READ")
CALL msh%OPEN()
CALL msh%READ()

CALL afile%Initiate(filename=outname, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL msh%ExportNodes(afile=afile)
CALL afile%CLOSE()
CALL afile%DEALLOCATE()

CALL afile%Initiate(filename=outname, status="OLD", action="READ")
CALL afile%OPEN()
CALL afile%ReadLines(val=lines)
CALL afile%DEALLOCATE()

! Test 1: 22 lines: tags, header, 9 blocks with 5 nodes
BLOCK
  CALL OK(SIZE(lines) .EQ. 22, "ExportNodes: number of lines")
END BLOCK

! Test 2: first line, header line and last line
BLOCK
  IF (SIZE(lines) .EQ. 22) THEN
    CALL OK(TRIM(lines(1)%chars()) .EQ. "$Nodes", &
            "ExportNodes: $Nodes")
    CALL OK(TRIM(lines(2)%chars()) .EQ. "9 5 1 5", &
            "ExportNodes: header line")
    CALL OK(TRIM(lines(22)%chars()) .EQ. "$EndNodes", &
            "ExportNodes: $EndNodes")
  END IF
END BLOCK

! Test 3: node block of point entity 1
BLOCK
  IF (SIZE(lines) .EQ. 22) THEN
    CALL OK(TRIM(lines(3)%chars()) .EQ. "0 1 0 1", &
            "ExportNodes: block line of point 1")
    CALL OK(TRIM(lines(4)%chars()) .EQ. "1", &
            "ExportNodes: node number of point 1")
  END IF
END BLOCK

! Test 4: node block of curve entity 1, which has no node
BLOCK
  IF (SIZE(lines) .EQ. 22) THEN
    CALL OK(TRIM(lines(15)%chars()) .EQ. "1 1 0 0", &
            "ExportNodes: block line of curve 1")
  END IF
END BLOCK

! Test 5: node block of surface entity 1
BLOCK
  IF (SIZE(lines) .EQ. 22) THEN
    CALL OK(TRIM(lines(19)%chars()) .EQ. "2 1 0 1", &
            "ExportNodes: block line of surface 1")
    CALL OK(TRIM(lines(20)%chars()) .EQ. "5", &
            "ExportNodes: node number of surface 1")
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
