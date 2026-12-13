!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate resets the node header to its default values
!
! After Deallocate the number of nodes, the number of entity blocks
! and the node tag bounds are 0, as in a new object. Both the
! type-bound method and the generic DEALLOCATE are shown.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE mshNodes_Class, ONLY: DEALLOCATE
USE mshNodes_Class, ONLY: mshNodes_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(mshNodes_) :: nodes

CALL e%SetQuietMode(math%yes)

! Test 1: a new object has zero values
BLOCK
  CALL OK(IsZero(nodes), "new object: all values are 0")
END BLOCK

! Test 2: the type-bound Deallocate resets a read object
BLOCK
  CALL ReadNodes(nodes)
  CALL OK(nodes%GetNumNodes() .EQ. 4, "before Deallocate: 4 nodes")
  CALL nodes%DEALLOCATE()
  CALL OK(IsZero(nodes), "Deallocate: all values are 0")
END BLOCK

! Test 3: the generic DEALLOCATE does the same
BLOCK
  CALL ReadNodes(nodes)
  CALL DEALLOCATE(nodes)
  CALL OK(IsZero(nodes), "DEALLOCATE (generic): all values are 0")
END BLOCK

CONTAINS

FUNCTION IsZero(obj) RESULT(ans)
  TYPE(mshNodes_), INTENT(IN) :: obj
  LOGICAL :: ans
  ans = obj%GetNumNodes() .EQ. 0 &
           .AND. obj%GetNumEntityBlocks() .EQ. 0 &
           .AND. obj%GetMinNodeTag() .EQ. 0 &
           .AND. obj%GetMaxNodeTag() .EQ. 0
END FUNCTION IsZero

SUBROUTINE ReadNodes(obj)
  TYPE(mshNodes_), INTENT(INOUT) :: obj
  TYPE(TxtFile_) :: mshFile
  TYPE(mshFormat_) :: mshFormat
  INTEGER(I4B) :: error

  CALL mshFile%Initiate(filename="./meshdata/mshNodes_dense.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL mshFormat%READ(mshFile=mshFile, error=error)
  CALL obj%READ(mshFile=mshFile, mshFormat=mshFormat, error=error)
  CALL mshFile%DEALLOCATE()
END SUBROUTINE ReadNodes

END PROGRAM main
