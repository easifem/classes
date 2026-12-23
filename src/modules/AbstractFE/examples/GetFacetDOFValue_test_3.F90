!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Project linear geometry nodal values on a cubic facet
!
! Uses GetFacetDOFValue with geometry nodal values (func). The solution
! element is a cubic triangle, the geometry element is linear. A linear
! function lies in the cubic facet space, so the projection reproduces
! it at every facet quadrature point. With onlyFaceBubble=.TRUE. only
! the two interior DOFs of the cubic edge are returned.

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
TYPE(TriangleH1LagrangeFE_) :: geometry
TYPE(ElemShapeData_) :: shapes, facets, geoShapes, geoFacets
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: xij(2, 3), ans(4), massMat(4, 4), nodal(2)
REAL(DFP), ALLOCATABLE :: samples(:)
INTEGER(I4B) :: ipiv(4), tsize, ip, nips
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

! The geometry stays linear; the solution element becomes cubic.
CALL geometry%Copy(obj)
CALL obj%SetOrder(order=3_I4B)
CALL obj%SetQuadratureOrder(order1=8_I4B)

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP]

CALL obj%GetGlobalFacetElemShapeData2( &
  geofeptr=geometry, elemsd=shapes, facetElemsd=facets, &
  geoElemsd=geoShapes, geoFacetElemsd=geoFacets, quad=quad, &
  facetQuad=facetQuad, xij=xij, localFaceNumber=1_I4B)

nips = facets%nips
ALLOCATE (samples(nips))

! Linear values along the first edge
nodal = [1.0_DFP, 3.0_DFP]

! Test 1: all four DOFs of the cubic edge reproduce the linear data
BLOCK
  LOGICAL :: isok
  CALL obj%GetFacetDOFValue( &
    elemsd=shapes, facetElemsd=facets, geoElemsd=geoShapes, &
    geoFacetElemsd=geoFacets, xij=xij, localFaceNumber=1_I4B, &
    func=nodal, ans=ans, tsize=tsize, massMat=massMat, ipiv=ipiv, &
    funcValue=samples, onlyFaceBubble=.FALSE., tVertices=2_I4B)
  CALL OK(tsize .EQ. 4_I4B, "all facet DOFs: tsize")
  isok = .TRUE.
  DO ip = 1, nips
    isok = isok .AND. &
           ABS(DOT_PRODUCT(facets%N(1:4, ip), ans(1:4)) - &
               DOT_PRODUCT(geoFacets%N(1:2, ip), nodal)) .LT. tol
  END DO
  CALL OK(isok, "all facet DOFs: linear data reproduced")
END BLOCK

! Test 2: onlyFaceBubble returns the interior DOFs of the edge only
BLOCK
  CALL obj%GetFacetDOFValue( &
    elemsd=shapes, facetElemsd=facets, geoElemsd=geoShapes, &
    geoFacetElemsd=geoFacets, xij=xij, localFaceNumber=1_I4B, &
    func=nodal, ans=ans, tsize=tsize, massMat=massMat, ipiv=ipiv, &
    funcValue=samples, onlyFaceBubble=.TRUE., tVertices=2_I4B)
  CALL OK(tsize .EQ. 2_I4B, "onlyFaceBubble: tsize")
END BLOCK

! Test 3: zero nodal values give zero bubble coefficients
BLOCK
  nodal = 0.0_DFP
  CALL obj%GetFacetDOFValue( &
    elemsd=shapes, facetElemsd=facets, geoElemsd=geoShapes, &
    geoFacetElemsd=geoFacets, xij=xij, localFaceNumber=1_I4B, &
    func=nodal, ans=ans, tsize=tsize, massMat=massMat, ipiv=ipiv, &
    funcValue=samples, onlyFaceBubble=.TRUE., tVertices=2_I4B)
  CALL OK(ALL(ABS(ans(1:tsize)) .LT. tol), "onlyFaceBubble: zero data")
END BLOCK

CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
IF (ALLOCATED(samples)) DEALLOCATE (samples)
END PROGRAM main
