!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetFacetElements method of the reference element classes

PROGRAM main
USE AbstractRefElement_Class, ONLY: AbstractRefElementPointer_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE RefHexahedron_Class, ONLY: RefHexahedron_
USE RefLine_Class, ONLY: RefLine_
USE RefPoint_Class, ONLY: RefPoint_
USE RefTetrahedron_Class, ONLY: RefTetrahedron_
USE RefTriangle_Class, ONLY: RefTriangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: bc = "H1"
CHARACTER(*), PARAMETER :: bi = "LagrangeInterpolation"

CALL e%SetQuietMode(math%yes)

! Test 1: a point has no facets
BLOCK
  TYPE(RefPoint_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)

  CALL obj%Initiate(nsd=1, baseContinuity=bc, baseInterpolation=bi)
  CALL obj%GetFacetElements(facets)
  CALL OK(SIZE(facets) .EQ. 0, "point: no facets")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a line has 2 point facets
BLOCK
  TYPE(RefLine_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)

  CALL obj%Initiate(nsd=1, baseContinuity=bc, baseInterpolation=bi)
  CALL obj%GetFacetElements(facets)
  CALL OK(SIZE(facets) .EQ. 2, "line: 2 facets")
  CALL OK(facets(1)%ptr%GetName() .EQ. Point1, "line: facets are points")
  CALL OK(facets(2)%ptr%GetNNE() .EQ. 1, "line: a facet has 1 node")
  CALL FreeFacets(facets)
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: a triangle has 3 line facets with the nsd of the triangle
BLOCK
  TYPE(RefTriangle_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)
  INTEGER(I4B) :: ii

  CALL obj%Initiate(nsd=2, baseContinuity=bc, baseInterpolation=bi)
  CALL obj%GetFacetElements(facets)
  CALL OK(SIZE(facets) .EQ. 3, "triangle: 3 facets")
  CALL OK(ALL([(facets(ii)%ptr%GetName(), ii=1, 3)] .EQ. Line2), &
          "triangle: facets are lines")
  CALL OK(facets(1)%ptr%GetNSD() .EQ. 2, "triangle: facet nsd is 2")
  CALL FreeFacets(facets)
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: a tetrahedron has 4 triangle facets
BLOCK
  TYPE(RefTetrahedron_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)
  INTEGER(I4B) :: ii

  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  CALL obj%GetFacetElements(facets)
  CALL OK(SIZE(facets) .EQ. 4, "tetrahedron: 4 facets")
  CALL OK(ALL([(facets(ii)%ptr%GetName(), ii=1, 4)] .EQ. Triangle3), &
          "tetrahedron: facets are triangles")
  CALL FreeFacets(facets)
  CALL obj%DEALLOCATE()
END BLOCK

! Test 5: a hexahedron has 6 quadrangle facets
BLOCK
  TYPE(RefHexahedron_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)
  INTEGER(I4B) :: ii

  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  CALL obj%GetFacetElements(facets)
  CALL OK(SIZE(facets) .EQ. 6, "hexahedron: 6 facets")
  CALL OK(ALL([(facets(ii)%ptr%GetName(), ii=1, 6)] .EQ. Quadrangle4), &
          "hexahedron: facets are quadrangles")
  CALL OK(facets(6)%ptr%GetNNE() .EQ. 4, "hexahedron: a facet has 4 nodes")
  CALL FreeFacets(facets)
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

! Deallocates the facet elements made by GetFacetElements
SUBROUTINE FreeFacets(facets)
  TYPE(AbstractRefElementPointer_), ALLOCATABLE, INTENT(INOUT) :: facets(:)
  INTEGER(I4B) :: ii

  DO ii = 1, SIZE(facets)
    CALL facets(ii)%ptr%DEALLOCATE()
    DEALLOCATE (facets(ii)%ptr)
  END DO
  DEALLOCATE (facets)
END SUBROUTINE FreeFacets

END PROGRAM main
