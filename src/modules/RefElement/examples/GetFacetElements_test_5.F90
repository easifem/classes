!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Testing that GetFacetElements places the facets on the element

PROGRAM main
USE AbstractRefElement_Class, ONLY: AbstractRefElementPointer_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RefHexahedron_Class, ONLY: RefHexahedron_
USE RefLine_Class, ONLY: RefLine_
USE RefQuadrangle_Class, ONLY: RefQuadrangle_
USE RefTetrahedron_Class, ONLY: RefTetrahedron_
USE RefTriangle_Class, ONLY: RefTriangle_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: bc = "H1"
CHARACTER(*), PARAMETER :: bi = "LagrangeInterpolation"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: zero = 0.0_DFP
REAL(DFP), PARAMETER :: one = 1.0_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the point facets are the ends of the biunit line
BLOCK
  TYPE(RefLine_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)

  CALL obj%Initiate(nsd=1, baseContinuity=bc, baseInterpolation=bi)
  CALL obj%GetFacetElements(facets)
  CALL OK(HasNodes(facets(1), RESHAPE([-one, zero, zero], [3, 1])), &
          "line: first point is at x = -1")
  CALL OK(HasNodes(facets(2), RESHAPE([one, zero, zero], [3, 1])), &
          "line: second point is at x = 1")
  CALL FreeFacets(facets)
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: the line facets are the edges of the unit triangle
BLOCK
  TYPE(RefTriangle_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)
  TYPE(String) :: bc0, bi0

  CALL obj%Initiate(nsd=2, baseContinuity=bc, baseInterpolation=bi)
  CALL obj%GetFacetElements(facets)
  CALL OK(HasNodes(facets(1), RESHAPE([zero, zero, one, zero], [2, 2])), &
          "triangle: edge 1 is from (0,0) to (1,0)")
  CALL OK(HasNodes(facets(2), RESHAPE([one, zero, zero, one], [2, 2])), &
          "triangle: edge 2 is from (1,0) to (0,1)")
  CALL OK(HasNodes(facets(3), RESHAPE([zero, one, zero, zero], [2, 2])), &
          "triangle: edge 3 is from (0,1) to (0,0)")

  CALL facets(2)%ptr%GetParam(baseContinuity=bc0, baseInterpolation=bi0)
  CALL OK(bc0%chars() .EQ. bc, "triangle: edge has baseContinuity")
  CALL OK(bi0%chars() .EQ. bi, "triangle: edge has baseInterpolation")

  CALL FreeFacets(facets)
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: the line facets are the edges of the biunit quadrangle
BLOCK
  TYPE(RefQuadrangle_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)

  CALL obj%Initiate(nsd=2, baseContinuity=bc, baseInterpolation=bi)
  CALL obj%GetFacetElements(facets)
  CALL OK(HasNodes(facets(2), RESHAPE([one, -one, one, one], [2, 2])), &
          "quadrangle: edge 2 is from (1,-1) to (1,1)")
  CALL OK(HasNodes(facets(4), RESHAPE([-one, one, -one, -one], [2, 2])), &
          "quadrangle: edge 4 is from (-1,1) to (-1,-1)")
  CALL FreeFacets(facets)
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: the last facet of the unit tetrahedron is the inclined face
BLOCK
  TYPE(RefTetrahedron_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)

  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  CALL obj%GetFacetElements(facets)
  CALL OK(HasNodes(facets(4), RESHAPE([ &
                                      one, zero, zero, &
                                      zero, one, zero, &
                                      zero, zero, one], [3, 3])), &
          "tetrahedron: face 4 has nodes 2, 3 and 4")
  CALL FreeFacets(facets)
  CALL obj%DEALLOCATE()
END BLOCK

! Test 5: the second facet of the biunit hexahedron is the face z = 1
BLOCK
  TYPE(RefHexahedron_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)

  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  CALL obj%GetFacetElements(facets)
  CALL OK(HasNodes(facets(2), RESHAPE([ &
                                      -one, -one, one, &
                                      one, -one, one, &
                                      one, one, one, &
                                      -one, one, one], [3, 4])), &
          "hexahedron: face 2 has nodes 5, 6, 7 and 8")
  CALL FreeFacets(facets)
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

! Returns true if the nodes of the facet are the columns of xij
FUNCTION HasNodes(facet, xij) RESULT(ans)
  TYPE(AbstractRefElementPointer_), INTENT(IN) :: facet
  REAL(DFP), INTENT(IN) :: xij(:, :)
  LOGICAL :: ans

  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = facet%ptr%GetNodeCoord()
  ans = ALL(SHAPE(x) .EQ. SHAPE(xij))
  IF (ans) ans = ALL(ABS(x - xij) .LT. tol)
END FUNCTION HasNodes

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
