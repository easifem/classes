!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Testing GetFacetElements for elements initiated from xij

PROGRAM main
USE AbstractRefElement_Class, ONLY: AbstractRefElement_
USE AbstractRefElement_Class, ONLY: AbstractRefElementPointer_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ReferenceTopology_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RefHexahedron_Class, ONLY: RefHexahedron_
USE RefLine_Class, ONLY: RefLine_
USE RefPrism_Class, ONLY: RefPrism_
USE RefPyramid_Class, ONLY: RefPyramid_
USE RefQuadrangle_Class, ONLY: RefQuadrangle_
USE RefTetrahedron_Class, ONLY: RefTetrahedron_
USE RefTriangle_Class, ONLY: RefTriangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: zero = 0.0_DFP
REAL(DFP), PARAMETER :: one = 1.0_DFP
REAL(DFP), PARAMETER :: two = 2.0_DFP
REAL(DFP), PARAMETER :: three = 3.0_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the facets of a line are its end points
BLOCK
  TYPE(RefLine_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)
  REAL(DFP), ALLOCATABLE :: xij(:, :)

  CALL obj%Initiate(nsd=1, xij=RESHAPE([two, three], [1, 2]))
  CALL obj%GetFacetElements(facets)
  CALL OK(SIZE(facets) .EQ. 2, "line: 2 facets")

  xij = facets(1)%ptr%GetNodeCoord()
  CALL OK(ALL(SHAPE(xij) .EQ. [3, 1]), "line: a point has 3 coordinates")
  CALL OK(ALL(ABS(xij(:, 1) - [two, zero, zero]) .LT. tol), &
          "line: first point is at x = 2")
  xij = facets(2)%ptr%GetNodeCoord()
  CALL OK(ALL(ABS(xij(:, 1) - [three, zero, zero]) .LT. tol), &
          "line: second point is at x = 3")

  CALL FreeFacets(facets)
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: the facets of a triangle are its edges
BLOCK
  TYPE(RefTriangle_) :: obj

  CALL obj%Initiate(nsd=2, xij=RESHAPE([ &
                                       zero, zero, &
                                       two, zero, &
                                       zero, three], [2, 3]))
  CALL CheckFacets(obj, 3, "triangle")
END BLOCK

! Test 3: the facets of a quadrangle are its edges
BLOCK
  TYPE(RefQuadrangle_) :: obj

  CALL obj%Initiate(nsd=2, xij=RESHAPE([ &
                                       zero, zero, &
                                       two, zero, &
                                       three, three, &
                                       zero, one], [2, 4]))
  CALL CheckFacets(obj, 4, "quadrangle")
END BLOCK

! Test 4: the facets of a tetrahedron are its faces
BLOCK
  TYPE(RefTetrahedron_) :: obj

  CALL obj%Initiate(nsd=3, xij=RESHAPE([ &
                                       zero, zero, zero, &
                                       two, zero, zero, &
                                       zero, three, zero, &
                                       zero, zero, one], [3, 4]))
  CALL CheckFacets(obj, 4, "tetrahedron")
END BLOCK

! Test 5: the facets of a hexahedron are its faces
BLOCK
  TYPE(RefHexahedron_) :: obj

  CALL obj%Initiate(nsd=3, xij=RESHAPE([ &
                                       zero, zero, zero, &
                                       two, zero, zero, &
                                       two, three, zero, &
                                       zero, three, zero, &
                                       zero, zero, one, &
                                       two, zero, one, &
                                       two, three, one, &
                                       zero, three, one], [3, 8]))
  CALL CheckFacets(obj, 6, "hexahedron")
END BLOCK

! Test 6: the facets of a prism are triangles and quadrangles
BLOCK
  TYPE(RefPrism_) :: obj

  CALL obj%Initiate(nsd=3, xij=RESHAPE([ &
                                       zero, zero, zero, &
                                       two, zero, zero, &
                                       zero, three, zero, &
                                       zero, zero, one, &
                                       two, zero, one, &
                                       zero, three, one], [3, 6]))
  CALL CheckFacets(obj, 5, "prism")
END BLOCK

! Test 7: the facets of a pyramid are a quadrangle and triangles
BLOCK
  TYPE(RefPyramid_) :: obj

  CALL obj%Initiate(nsd=3, xij=RESHAPE([ &
                                       zero, zero, zero, &
                                       two, zero, zero, &
                                       two, three, zero, &
                                       zero, three, zero, &
                                       one, one, one], [3, 5]))
  CALL CheckFacets(obj, 5, "pyramid")
END BLOCK

CONTAINS

! Checks the number, type, nsd and nodes of the facets, then frees obj
SUBROUTINE CheckFacets(obj, tFacet, msg)
  CLASS(AbstractRefElement_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: tFacet
  CHARACTER(*), INTENT(IN) :: msg

  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)
  TYPE(ReferenceTopology_), ALLOCATABLE :: topo(:)
  REAL(DFP), ALLOCATABLE :: xij(:, :), facetXij(:, :)
  INTEGER(I4B) :: ii
  LOGICAL :: sameName, sameNSD, sameNodes

  CALL obj%GetFacetElements(facets)
  CALL OK(SIZE(facets) .EQ. tFacet, msg//": number of facets")

  topo = obj%GetTopology(xidim=obj%GetXidimension() - 1)
  xij = obj%GetNodeCoord()

  sameName = .TRUE.
  sameNSD = .TRUE.
  sameNodes = .TRUE.
  DO ii = 1, tFacet
    sameName = sameName .AND. facets(ii)%ptr%GetName() .EQ. topo(ii)%name
    sameNSD = sameNSD .AND. facets(ii)%ptr%GetNSD() .EQ. obj%GetNSD()

    facetXij = facets(ii)%ptr%GetNodeCoord()
    IF (ALL(SHAPE(facetXij) .EQ. [SIZE(xij, 1), &
                                  SIZE(topo(ii)%nptrs)])) THEN
      sameNodes = sameNodes .AND. &
                  ALL(ABS(facetXij - xij(:, topo(ii)%nptrs)) .LT. tol)
    ELSE
      sameNodes = .FALSE.
    END IF
  END DO

  CALL OK(sameName, msg//": types of the facets")
  CALL OK(sameNSD, msg//": nsd of the facets")
  CALL OK(sameNodes, msg//": facets have the nodes of the element")

  CALL FreeFacets(facets)
  CALL obj%DEALLOCATE()
END SUBROUTINE CheckFacets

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
