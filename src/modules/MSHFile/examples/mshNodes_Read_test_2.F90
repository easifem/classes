!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a sparse msh 4.1 file and a msh 2.2 file
!
! In the sparse file the node tags are 2, 5 and 9, so the tag range
! is larger than the number of nodes. In a msh 2.2 file the $Nodes
! header has only the number of nodes; Read leaves the number of
! entity blocks and the tag bounds at 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE mshNodes_Class, ONLY: mshNodes_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: msh 4.1 file with sparse node tags
BLOCK
  TYPE(TxtFile_) :: mshFile
  TYPE(mshFormat_) :: mshFormat
  TYPE(mshNodes_) :: nodes
  INTEGER(I4B) :: error

  CALL mshFile%Initiate(filename="./meshdata/mshNodes_sparse.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL mshFormat%READ(mshFile=mshFile, error=error)
  CALL nodes%READ(mshFile=mshFile, mshFormat=mshFormat, error=error)

  CALL OK(error .EQ. 0, "Read (sparse): error is 0")
  CALL OK(nodes%GetNumEntityBlocks() .EQ. 1, &
          "Read (sparse): 1 entity block")
  CALL OK(nodes%GetNumNodes() .EQ. 3, "Read (sparse): 3 nodes")
  CALL OK(nodes%GetMinNodeTag() .EQ. 2, "Read (sparse): min tag 2")
  CALL OK(nodes%GetMaxNodeTag() .EQ. 9, "Read (sparse): max tag 9")

  CALL nodes%DEALLOCATE()
  CALL mshFile%DEALLOCATE()
END BLOCK

! Test 2: msh 2.2 file reads only the number of nodes
BLOCK
  TYPE(TxtFile_) :: mshFile
  TYPE(mshFormat_) :: mshFormat
  TYPE(mshNodes_) :: nodes
  INTEGER(I4B) :: error

  CALL mshFile%Initiate(filename="./meshdata/mshNodes_v2.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL mshFormat%READ(mshFile=mshFile, error=error)
  CALL OK(mshFormat%GetMajorVersion() .EQ. 2, &
          "Read (msh 2.2): major version is 2")

  CALL nodes%READ(mshFile=mshFile, mshFormat=mshFormat, error=error)

  CALL OK(error .EQ. 0, "Read (msh 2.2): error is 0")
  CALL OK(nodes%GetNumNodes() .EQ. 4, "Read (msh 2.2): 4 nodes")
  CALL OK(nodes%GetNumEntityBlocks() .EQ. 0, &
          "Read (msh 2.2): entity blocks stay 0")
  CALL OK(nodes%GetMinNodeTag() .EQ. 0, "Read (msh 2.2): min tag 0")
  CALL OK(nodes%GetMaxNodeTag() .EQ. 0, "Read (msh 2.2): max tag 0")

  CALL nodes%DEALLOCATE()
  CALL mshFile%DEALLOCATE()
END BLOCK

END PROGRAM main
