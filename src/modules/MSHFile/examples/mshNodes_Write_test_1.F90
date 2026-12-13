!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write writes the header line of the $Nodes section
!
! Write writes one line: the number of entity blocks, the number of
! nodes, the minimum node tag and the maximum node tag. It does not
! write the `$Nodes` and `$EndNodes` lines or the node blocks; the
! caller writes them (see MSHFile_ ExportNodes).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE mshNodes_Class, ONLY: mshNodes_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outfile = "./mshNodes_Write_test_1_out.txt"
TYPE(mshNodes_) :: nodes

CALL e%SetQuietMode(math%yes)

! read the header from the sparse mesh: 1 3 2 9
BLOCK
  TYPE(TxtFile_) :: mshFile
  TYPE(mshFormat_) :: mshFormat
  INTEGER(I4B) :: error

  CALL mshFile%Initiate(filename="./meshdata/mshNodes_sparse.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL mshFormat%READ(mshFile=mshFile, error=error)
  CALL nodes%READ(mshFile=mshFile, mshFormat=mshFormat, error=error)
  CALL mshFile%DEALLOCATE()
END BLOCK

! write the header to a new file
BLOCK
  TYPE(TxtFile_) :: afile

  CALL afile%Initiate(filename=outfile, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL nodes%WRITE(afile=afile)
  CALL afile%DEALLOCATE()
END BLOCK

! Test 1: the file holds the header values in the right order
! Test 2: the file holds only one line
BLOCK
  TYPE(TxtFile_) :: afile
  INTEGER(I4B) :: numBlocks, numNodes, minTag, maxTag, iostat
  CHARACTER(100) :: line
  CHARACTER(256) :: iomsg

  CALL afile%Initiate(filename=outfile, status="OLD", action="READ")
  CALL afile%OPEN()

  READ (afile%GetUnitNo(), *) numBlocks, numNodes, minTag, maxTag
  CALL OK(numBlocks .EQ. 1 .AND. numNodes .EQ. 3 .AND. &
          minTag .EQ. 2 .AND. maxTag .EQ. 9, &
          "Write: line is 1 3 2 9")

  READ (afile%GetUnitNo(), "(A)", IOSTAT=iostat, IOMSG=iomsg) line
  CALL OK(IS_IOSTAT_END(iostat), "Write: only one line is written")

  CALL afile%DEALLOCATE(delete=math%yes)
END BLOCK

CALL nodes%DEALLOCATE()
END PROGRAM main
