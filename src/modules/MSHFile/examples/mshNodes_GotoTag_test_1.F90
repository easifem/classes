!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GotoTag moves the file to the line after $Nodes
!
! GotoTag sets error to 0 and leaves the file after the `$Nodes`
! line. It sets error to -2 when the file has no `$Nodes` line, and
! to -1 when the file is not open for reading. The error cases need
! `e%SetStopOnError(.FALSE.)`, because GotoTag raises an error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshNodes_Class, ONLY: mshNodes_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(mshNodes_) :: nodes

CALL e%SetQuietMode(math%yes)

! Test 1: GotoTag finds $Nodes; the next line is the header
BLOCK
  TYPE(TxtFile_) :: mshFile
  INTEGER(I4B) :: error, numBlocks, numNodes, minTag, maxTag

  CALL mshFile%Initiate(filename="./meshdata/mshNodes_dense.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()

  error = -100
  CALL nodes%GotoTag(mshFile=mshFile, error=error)
  CALL OK(error .EQ. 0, "GotoTag: error is 0")

  READ (mshFile%GetUnitNo(), *) numBlocks, numNodes, minTag, maxTag
  CALL OK(numBlocks .EQ. 2 .AND. numNodes .EQ. 4 .AND. &
          minTag .EQ. 1 .AND. maxTag .EQ. 4, &
          "GotoTag: next line is the $Nodes header")

  ! Test 2: a second call finds $Nodes again from a later position
  CALL nodes%GotoTag(mshFile=mshFile, error=error)
  CALL OK(error .EQ. 0, "GotoTag (second call): error is 0")

  READ (mshFile%GetUnitNo(), *) numBlocks, numNodes, minTag, maxTag
  CALL OK(numBlocks .EQ. 2 .AND. numNodes .EQ. 4, &
          "GotoTag (second call): next line is the header")

  CALL mshFile%DEALLOCATE()
END BLOCK

CALL e%SetStopOnError(math%no)

! Test 3: a file without $Nodes gives error = -2
BLOCK
  TYPE(TxtFile_) :: mshFile
  INTEGER(I4B) :: error

  CALL mshFile%Initiate(filename="./meshdata/mshNodes_notag.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()

  error = 0
  CALL nodes%GotoTag(mshFile=mshFile, error=error)
  CALL OK(error .EQ. -2, "GotoTag (no $Nodes): error is -2")

  CALL mshFile%DEALLOCATE()
END BLOCK

! Test 4: a file opened for writing gives error = -1
BLOCK
  TYPE(TxtFile_) :: mshFile
  INTEGER(I4B) :: error

  CALL mshFile%Initiate(filename="./mshNodes_GotoTag_test_1_out.txt", &
                        status="REPLACE", action="WRITE")
  CALL mshFile%OPEN()

  error = 0
  CALL nodes%GotoTag(mshFile=mshFile, error=error)
  CALL OK(error .EQ. -1, "GotoTag (write only): error is -1")

  CALL mshFile%DEALLOCATE(delete=math%yes)
END BLOCK

CALL e%SetStopOnError(math%yes)
END PROGRAM main
