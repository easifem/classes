!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the connectivity of the elements of an entity
!
! SetConnectivity stores the connectivity, one element per column.
! GetConnectivity() returns the whole array. GetConnectivity(elemNum)
! returns the column of element elemNum, a local index from 1 to the
! number of elements. A new entity returns an array of shape (0, 0).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshEntity_Class, ONLY: mshEntity_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(mshEntity_) :: obj
INTEGER(I4B) :: con(3, 2)

CALL e%SetQuietMode(math%yes)

! two 3-node triangles
con = RESHAPE([1, 2, 3, 2, 4, 3], [3, 2])

! Test 1: a new entity has no connectivity
BLOCK
  CALL OK(SIZE(obj%GetConnectivity()) .EQ. 0, &
          "GetConnectivity: empty")
END BLOCK

CALL obj%SetConnectivity(con)

! Test 2: the whole connectivity
BLOCK
  CALL OK(ALL(SHAPE(obj%GetConnectivity()) .EQ. [3, 2]), &
          "GetConnectivity: shape")
  CALL OK(ALL(obj%GetConnectivity() .EQ. con), &
          "GetConnectivity: values")
END BLOCK

! Test 3: the connectivity of one element
BLOCK
  CALL OK(ALL(obj%GetConnectivity(elemNum=1) .EQ. [1, 2, 3]), &
          "GetConnectivity(elemNum=1)")
  CALL OK(ALL(obj%GetConnectivity(elemNum=2) .EQ. [2, 4, 3]), &
          "GetConnectivity(elemNum=2)")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
