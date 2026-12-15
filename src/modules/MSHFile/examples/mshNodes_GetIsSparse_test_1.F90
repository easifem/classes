!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: GetIsSparse tells if the node tags have gaps
!
! The first file has the node tags 2, 5 and 9. The second file has the
! tags 1 to 4. The test also reads a file without nodes and a msh 2.2
! file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE mshFormat_Class, ONLY: mshFormat_
USE mshNodes_Class, ONLY: mshNodes_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(mshNodes_) :: nodes

CALL e%SetQuietMode(math%yes)

! Test 1: a new object
CALL OK(.NOT. nodes%GetIsSparse(), "GetIsSparse: new object")

! Test 2: tags with gaps
CALL CheckFile("./meshdata/mshNodes_sparse.msh", math%yes)

! Test 3: tags without gaps
CALL CheckFile("./meshdata/mshNodes_dense.msh", math%no)

! Test 4: no nodes
CALL CheckFile("./meshdata/mshNodes_empty.msh", math%no)

! Test 5: msh 2.2 file
CALL CheckFile("./meshdata/mshNodes_v2.msh", math%no)

CALL nodes%DEALLOCATE()

CONTAINS

SUBROUTINE CheckFile(filename, expected)
  CHARACTER(*), INTENT(IN) :: filename
  !! mesh file to read
  LOGICAL(LGT), INTENT(IN) :: expected
  !! expected value of GetIsSparse

  TYPE(TxtFile_) :: mshFile
  TYPE(mshFormat_) :: fmt
  INTEGER(I4B) :: error

  error = 0
  CALL mshFile%Initiate(filename=filename, status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL fmt%READ(mshFile=mshFile, error=error)
  CALL nodes%READ(mshFile=mshFile, mshFormat=fmt, error=error)
  CALL mshFile%DEALLOCATE()

  CALL OK(error .EQ. 0, "Read: "//filename)
  CALL OK(nodes%GetIsSparse() .EQV. expected, "GetIsSparse: "//filename)
END SUBROUTINE CheckFile

END PROGRAM main
