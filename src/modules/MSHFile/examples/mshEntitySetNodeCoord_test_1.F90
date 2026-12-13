!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the node coordinates of an entity
!
! SetNodeCoord stores the node coordinates of an entity, one node
! per column (rows x, y, z). GetNodeCoord returns them. A new entity
! returns an array of shape (0, 0).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE mshEntity_Class, ONLY: mshEntity_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(mshEntity_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new entity has no coordinates
BLOCK
  CALL OK(SIZE(obj%GetNodeCoord()) .EQ. 0, "GetNodeCoord: empty")
END BLOCK

! Test 2: set the coordinates of two nodes
BLOCK
  REAL(DFP) :: xij(3, 2)

  xij = RESHAPE([0.0_DFP, 1.0_DFP, 2.0_DFP, &
                 3.0_DFP, 4.0_DFP, 5.0_DFP], [3, 2])
  CALL obj%SetNodeCoord(xij)
  CALL OK(ALL(SHAPE(obj%GetNodeCoord()) .EQ. [3, 2]), &
          "GetNodeCoord: shape")
  CALL OK(ALL(ABS(obj%GetNodeCoord() - xij) .LT. tol), &
          "GetNodeCoord: values")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
