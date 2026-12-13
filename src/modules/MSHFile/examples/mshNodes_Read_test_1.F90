!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the header of the $Nodes section of a msh 4.1 file
!
! The mesh file has 4 nodes with tags 1 to 4, split into 2 entity
! blocks. Read reads the header line `2 4 1 4` of $Nodes. The getters
! GetNumEntityBlocks, GetNumNodes, GetMinNodeTag and GetMaxNodeTag
! then return these values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE mshNodes_Class, ONLY: mshNodes_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: meshfile = "./meshdata/mshNodes_dense.msh"
TYPE(TxtFile_) :: mshFile
TYPE(mshFormat_) :: mshFormat
TYPE(mshNodes_) :: nodes
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

CALL mshFile%Initiate(filename=meshfile, status="OLD", action="READ")
CALL mshFile%OPEN()

! the format decides which header layout Read expects
CALL mshFormat%READ(mshFile=mshFile, error=error)

! Test 1: Read returns error = 0 when $Nodes exists
BLOCK
  error = -100
  CALL nodes%READ(mshFile=mshFile, mshFormat=mshFormat, error=error)
  CALL OK(error .EQ. 0, "Read: error is 0")
END BLOCK

! Test 2: GetNumEntityBlocks returns the first header value
BLOCK
  CALL OK(nodes%GetNumEntityBlocks() .EQ. 2, &
          "GetNumEntityBlocks: 2 entity blocks")
END BLOCK

! Test 3: GetNumNodes returns the second header value
BLOCK
  CALL OK(nodes%GetNumNodes() .EQ. 4, "GetNumNodes: 4 nodes")
END BLOCK

! Test 4: GetMinNodeTag returns the third header value
BLOCK
  CALL OK(nodes%GetMinNodeTag() .EQ. 1, "GetMinNodeTag: 1")
END BLOCK

! Test 5: GetMaxNodeTag returns the fourth header value
BLOCK
  CALL OK(nodes%GetMaxNodeTag() .EQ. 4, "GetMaxNodeTag: 4")
END BLOCK

! Test 6: Read leaves the file at the first entity block line
BLOCK
  INTEGER(I4B) :: entityDim, entityTag, parametric, numNodesInBlock

  READ (mshFile%GetUnitNo(), *) entityDim, entityTag, parametric, &
    numNodesInBlock
  CALL OK(entityDim .EQ. 2 .AND. entityTag .EQ. 1 &
          .AND. parametric .EQ. 0 .AND. numNodesInBlock .EQ. 2, &
          "Read: next line is the first entity block")
END BLOCK

CALL nodes%DEALLOCATE()
CALL mshFile%DEALLOCATE()
END PROGRAM main
