!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write the $Nodes section when the mesh file omits empty blocks
!
! The mesh file has 9 entities but only 5 node blocks, because it omits
! the blocks of the 4 curves, which have no nodes. ExportNodes(afile)
! writes a block for each entity, so the header must say 9 blocks. The
! test also exports the whole mesh and reads it again.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MSHFile_Class, ONLY: MSHFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/missing_node_blocks.msh"
CHARACTER(*), PARAMETER :: outname = "ExportNodes_test_2.txt"
CHARACTER(*), PARAMETER :: outmsh = "ExportNodes_test_2.msh"
TYPE(MSHFile_) :: msh, msh2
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

! Test 2: the header gives the number of blocks written
BLOCK
  IF (SIZE(lines) .EQ. 22) THEN
    CALL OK(TRIM(lines(2)%chars()) .EQ. "9 5 1 5", &
            "ExportNodes: header line")
  END IF
END BLOCK

! Test 3: the last block is found when the exported mesh is read again
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)

  CALL afile%Initiate(filename=outmsh, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL msh%Export(afile=afile)
  CALL afile%CLOSE()
  CALL afile%DEALLOCATE()

  CALL msh2%Initiate(filename=outmsh, status="OLD", action="READ")
  CALL msh2%OPEN()
  CALL msh2%READ()

  nptrs = msh2%GetIntNodeNumber(dim=2, tag=1)
  CALL OK(SIZE(nptrs) .EQ. 1, "ExportNodes: size, surface 1")
  IF (SIZE(nptrs) .EQ. 1) THEN
    CALL OK(nptrs(1) .EQ. 5, "ExportNodes: node of surface 1")
  END IF
END BLOCK

CALL msh2%DEALLOCATE()
CALL msh%DEALLOCATE()

! delete the files written by the test
BLOCK
  INTEGER :: unitno
  OPEN (NEWUNIT=unitno, FILE=outname, STATUS="OLD", &
        ACTION="READWRITE")
  CLOSE (unitno, STATUS="DELETE")
  OPEN (NEWUNIT=unitno, FILE=outmsh, STATUS="OLD", &
        ACTION="READWRITE")
  CLOSE (unitno, STATUS="DELETE")
END BLOCK
END PROGRAM main
