!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the node counter of a physical group
!
! setNumNodes replaces the node counter of one physical group with a
! given value. getNumNodes returns the counters of all groups.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(mshPhysicalNames_) :: obj
TYPE(TxtFile_) :: mshFile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

CALL mshFile%Initiate(filename="./meshdata/physical_names.msh", &
                      status="OLD", action="READ")
CALL mshFile%OPEN()
CALL obj%READ(mshFile=mshFile, error=error)
CALL mshFile%DEALLOCATE()

! Test 1: set one counter
BLOCK
  CALL obj%setNumNodes(indx=3, numNode=12)
  CALL OK(ALL(obj%getNumNodes() .EQ. [0, 0, 12, 0, 0, 0]), &
          "setNumNodes: set group 3")
END BLOCK

! Test 2: a new value replaces the old one
BLOCK
  CALL obj%IncNumNodes(indx=3, incr=4)
  CALL obj%setNumNodes(indx=3, numNode=2)
  CALL OK(ALL(obj%getNumNodes() .EQ. [0, 0, 2, 0, 0, 0]), &
          "setNumNodes: replaces the counter")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
