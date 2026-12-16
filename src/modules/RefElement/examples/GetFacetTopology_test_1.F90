!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetFacetTopology routine of Topology class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Tetrahedron20
USE GlobalData, ONLY: Triangle3
USE Test_Method, ONLY: OK
USE Topology_Class, ONLY: GetFacetTopology
USE Topology_Class, ONLY: Topology_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: facets of a line are its end points
BLOCK
  TYPE(Topology_) :: facets(2)

  CALL GetFacetTopology(elemType=Line2, nptrs=[5, 9], ans=facets)
  CALL OK(ALL(facets(1)%GetNptrs() .EQ. [5]), "line: first facet is 5")
  CALL OK(ALL(facets(2)%GetNptrs() .EQ. [9]), "line: second facet is 9")
  CALL OK(facets(1)%GetName() .EQ. Point1, "line: facets are points")
  CALL OK(facets(2)%GetXiDimension() .EQ. 0, "line: facet xidim is 0")
END BLOCK

! Test 2: facets of a triangle use the global node numbers
BLOCK
  TYPE(Topology_) :: facets(3)

  CALL GetFacetTopology(elemType=Triangle3, nptrs=[10, 20, 30], &
                        ans=facets)
  CALL OK(ALL(facets(1)%GetNptrs() .EQ. [10, 20]), &
          "triangle: edge 1 is [10, 20]")
  CALL OK(ALL(facets(2)%GetNptrs() .EQ. [20, 30]), &
          "triangle: edge 2 is [20, 30]")
  CALL OK(ALL(facets(3)%GetNptrs() .EQ. [30, 10]), &
          "triangle: edge 3 is [30, 10]")
  CALL OK(ALL(facets(:)%GetName() .EQ. Line2), "triangle: edges are Line2")
  CALL OK(ALL(facets(:)%GetXiDimension() .EQ. 1), &
          "triangle: edge xidim is 1")
END BLOCK

! Test 3: facets of a hexahedron are 6 quadrangles
BLOCK
  TYPE(Topology_) :: facets(6)

  CALL GetFacetTopology(elemType=Hexahedron8, &
                        nptrs=[1, 2, 3, 4, 5, 6, 7, 8], ans=facets)
  CALL OK(ALL(facets(1)%GetNptrs() .EQ. [1, 4, 3, 2]), &
          "hexahedron: face 1 is [1, 4, 3, 2]")
  CALL OK(ALL(facets(3)%GetNptrs() .EQ. [5, 6, 7, 8]), &
          "hexahedron: face 3 is [5, 6, 7, 8]")
  CALL OK(ALL(facets(:)%GetName() .EQ. Quadrangle4), &
          "hexahedron: faces are Quadrangle4")
END BLOCK

! Test 4: an element type without a case leaves ans unchanged
BLOCK
  TYPE(Topology_) :: facets(4)
  INTEGER(I4B) :: ii

  ! a debug build raises an error here, see GetFacetTopology_test_2
  CALL e%SetStopOnError(math%no)
  CALL GetFacetTopology(elemType=Tetrahedron20, &
                        nptrs=[(ii, ii=1, 20)], ans=facets)
  CALL e%SetStopOnError(math%yes)
  CALL OK(ALL(facets(:)%GetNNE() .EQ. 0), "Tetrahedron20: no facets set")
END BLOCK

END PROGRAM main
