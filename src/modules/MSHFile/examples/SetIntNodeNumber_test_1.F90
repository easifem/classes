!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the node numbers of an entity
!
! SetIntNodeNumber stores the node numbers of an entity.
! GetIntNodeNumber returns them, and GetTotalIntNodes returns how
! many there are. A new entity has no nodes.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE mshEntity_Class, ONLY: mshEntity_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(mshEntity_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new entity has no nodes
BLOCK
  CALL OK(obj%GetTotalIntNodes() .EQ. 0, "GetTotalIntNodes: 0 nodes")
  CALL OK(SIZE(obj%GetIntNodeNumber()) .EQ. 0, &
          "GetIntNodeNumber: empty")
END BLOCK

! Test 2: set three node numbers
BLOCK
  CALL obj%SetIntNodeNumber([4, 9, 2])
  CALL OK(obj%GetTotalIntNodes() .EQ. 3, "GetTotalIntNodes: 3 nodes")
  CALL OK(ALL(obj%GetIntNodeNumber() .EQ. [4, 9, 2]), &
          "GetIntNodeNumber: values")
END BLOCK

! Test 3: a second call replaces the node numbers
BLOCK
  CALL obj%SetIntNodeNumber([7])
  CALL OK(obj%GetTotalIntNodes() .EQ. 1, "SetIntNodeNumber: replace")
  CALL OK(ALL(obj%GetIntNodeNumber() .EQ. [7]), &
          "SetIntNodeNumber: new value")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
