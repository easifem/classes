!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read a msh 2.2 file into an object that holds msh 4.1 values
!
! The `$Nodes` header of a msh 2.2 file holds the number of nodes and
! nothing else. Read resets the object first. The entity blocks, the tag
! bounds and `isSparse` of the previous file do not remain.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE mshNodes_Class, ONLY: mshNodes_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file4 = "./meshdata/mshNodes_sparse.msh"
CHARACTER(*), PARAMETER :: file2 = "./meshdata/mshNodes_v2.msh"
TYPE(mshNodes_) :: nodes

CALL e%SetQuietMode(math%yes)

! Test 1: msh 4.1 file with the header "1 3 2 9"
BLOCK
  TYPE(mshFormat_) :: fmt
  TYPE(TxtFile_) :: mshFile
  INTEGER(I4B) :: error

  error = 0
  CALL mshFile%Initiate(filename=file4, status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL fmt%READ(mshFile=mshFile, error=error)
  CALL nodes%READ(mshFile=mshFile, mshFormat=fmt, error=error)
  CALL mshFile%DEALLOCATE()

  CALL OK(error .EQ. 0, "Read (msh 4.1): error is zero")
  CALL OK(nodes%GetNumEntityBlocks() .EQ. 1, &
          "Read (msh 4.1): numEntityBlocks")
  CALL OK(nodes%GetMaxNodeTag() .EQ. 9, "Read (msh 4.1): maxNodeTag")
END BLOCK

! Test 2: msh 2.2 file with 4 nodes, read into the same object
BLOCK
  TYPE(mshFormat_) :: fmt
  TYPE(TxtFile_) :: mshFile
  INTEGER(I4B) :: error

  error = 0
  CALL mshFile%Initiate(filename=file2, status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL fmt%READ(mshFile=mshFile, error=error)
  CALL nodes%READ(mshFile=mshFile, mshFormat=fmt, error=error)
  CALL mshFile%DEALLOCATE()

  CALL OK(error .EQ. 0, "Read (msh 2.2): error is zero")
  CALL OK(nodes%GetNumNodes() .EQ. 4, "Read (msh 2.2): numNodes")
  CALL OK(nodes%GetNumEntityBlocks() .EQ. 0, &
          "Read (msh 2.2): numEntityBlocks is reset")
  CALL OK(nodes%GetMinNodeTag() .EQ. 0, &
          "Read (msh 2.2): minNodeTag is reset")
  CALL OK(nodes%GetMaxNodeTag() .EQ. 0, &
          "Read (msh 2.2): maxNodeTag is reset")
END BLOCK

! Test 3: isSparse has no getter, so read it from the Display table
BLOCK
  CHARACTER(100) :: line, msg
  INTEGER(I4B) :: unitNo, ios
  LOGICAL :: isReset

  isReset = .FALSE.
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")
  CALL nodes%Display(Msg="", UnitNo=unitNo)
  REWIND (unitNo)
  readLines: DO
    READ (unitNo, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLines
    IF (INDEX(line, "isSparse") .GT. 0) isReset = INDEX(line, "F") .GT. 0
  END DO readLines
  CLOSE (unitNo)

  CALL OK(isReset, "Read (msh 2.2): isSparse is reset")
END BLOCK

CALL nodes%DEALLOCATE()

END PROGRAM main
