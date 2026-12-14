!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetTopology method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ReferenceTopology_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Triangle3
USE RefTriangle_Class, ONLY: RefTriangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RefTriangle_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate(nsd=2, baseContinuity="H1", &
                  baseInterpolation="LagrangeInterpolation")

! Test 1: without xidim all entities are returned
BLOCK
  TYPE(ReferenceTopology_), ALLOCATABLE :: topo(:)

  topo = obj%GetTopology()
  CALL OK(SIZE(topo) .EQ. 7, "all: 3 points, 3 edges and 1 face")
  CALL OK(topo(7)%name .EQ. Triangle3, "all: last entity is the cell")
END BLOCK

! Test 2: xidim = 0 gives the points
BLOCK
  TYPE(ReferenceTopology_), ALLOCATABLE :: topo(:)

  topo = obj%GetTopology(xidim=0)
  CALL OK(SIZE(topo) .EQ. 3, "xidim=0: 3 points")
  CALL OK(ALL(topo(:)%name .EQ. Point1), "xidim=0: names are Point1")
  CALL OK(topo(2)%nptrs(1) .EQ. 2, "xidim=0: second point is node 2")
END BLOCK

! Test 3: xidim = 1 gives the edges
BLOCK
  TYPE(ReferenceTopology_), ALLOCATABLE :: topo(:)

  topo = obj%GetTopology(xidim=1)
  CALL OK(SIZE(topo) .EQ. 3, "xidim=1: 3 edges")
  CALL OK(ALL(topo(:)%name .EQ. Line2), "xidim=1: names are Line2")
  CALL OK(SIZE(topo(1)%nptrs) .EQ. 2, "xidim=1: an edge has 2 nodes")
END BLOCK

! Test 4: xidim = 2 gives the cell
BLOCK
  TYPE(ReferenceTopology_), ALLOCATABLE :: topo(:)

  topo = obj%GetTopology(xidim=2)
  CALL OK(SIZE(topo) .EQ. 1, "xidim=2: 1 face")
  CALL OK(ALL(topo(1)%nptrs .EQ. [1, 2, 3]), "xidim=2: nodes 1, 2, 3")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
