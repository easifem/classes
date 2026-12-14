!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate reference shape data on each edge of a triangle
!
! GetLocalFacetElemShapeData is implemented by the child class. elemsd
! holds the cell shape functions at the facet points. facetElemsd holds
! the edge shape functions at the same points. For a linear triangle the
! cell shape function of the vertex opposite to the edge is zero there.
! Edge 1 joins vertices 1 and 2, edge 2 joins 2 and 3, edge 3 joins 3
! and 1.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd
TYPE(QuadraturePoint_) :: quad, facetQuad
INTEGER(I4B) :: iface, opposite, nips
INTEGER(I4B), PARAMETER :: oppositeVertex(3) = [3, 1, 2]
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
LOGICAL :: isSize, isUnity, isZero, isFacetUnity

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

isSize = .TRUE.
isUnity = .TRUE.
isZero = .TRUE.
isFacetUnity = .TRUE.

DO iface = 1, 3
  CALL obj%GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                    localFaceNumber=iface)
  CALL obj%GetLocalFacetElemShapeData(elemsd=elemsd, &
                                      facetElemsd=facetElemsd, quad=quad, &
                                      facetQuad=facetQuad, &
                                      localFaceNumber=iface)
  nips = facetElemsd%nips
  opposite = oppositeVertex(iface)

  isSize = isSize .AND. (elemsd%nns .EQ. 3_I4B) .AND. &
           (facetElemsd%nns .EQ. 2_I4B) .AND. (elemsd%nips .EQ. nips)
  isUnity = isUnity .AND. &
            ALL(ABS(SUM(elemsd%N(1:3, 1:nips), DIM=1) - 1.0_DFP) .LT. tol)
  isFacetUnity = isFacetUnity .AND. &
                 ALL(ABS(SUM(facetElemsd%N(1:2, 1:nips), DIM=1) - &
                         1.0_DFP) .LT. tol)
  isZero = isZero .AND. ALL(ABS(elemsd%N(opposite, 1:nips)) .LT. tol)
END DO

! Test 1: sizes of the cell and edge shape data
CALL OK(isSize, "three cell and two edge shape functions")

! Test 2: cell shape functions sum to one on each edge
CALL OK(isUnity, "cell shape functions sum to one")

! Test 3: edge shape functions sum to one
CALL OK(isFacetUnity, "edge shape functions sum to one")

! Test 4: opposite vertex function is zero on the edge
CALL OK(isZero, "opposite vertex function vanishes")

CALL obj%DEALLOCATE()
END PROGRAM main
