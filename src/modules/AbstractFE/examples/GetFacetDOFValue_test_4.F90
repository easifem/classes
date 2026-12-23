!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Pass an expression as the nodal values of a facet
!
! GetFacetDOFValue only reads the geometry nodal values func. So func can
! be an array constructor or another expression. On a linear Lagrange
! facet the DOFs are equal to the nodal values.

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
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(TriangleH1LagrangeFE_) :: geometry
TYPE(ElemShapeData_) :: shapes, facets, geoShapes, geoFacets
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: xij(2, 3), ans(2), massMat(2, 2)
REAL(DFP), ALLOCATABLE :: samples(:)
INTEGER(I4B) :: ipiv(2), tsize

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])
CALL geometry%Copy(obj)

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP]

CALL obj%GetGlobalFacetElemShapeData2( &
  geofeptr=geometry, elemsd=shapes, facetElemsd=facets, &
  geoElemsd=geoShapes, geoFacetElemsd=geoFacets, quad=quad, &
  facetQuad=facetQuad, xij=xij, localFaceNumber=1_I4B)
ALLOCATE (samples(facets%nips))

! Test 1: func is an array constructor
BLOCK
  CALL obj%GetFacetDOFValue( &
    elemsd=shapes, facetElemsd=facets, geoElemsd=geoShapes, &
    geoFacetElemsd=geoFacets, xij=xij, localFaceNumber=1_I4B, &
    func=[1.0_DFP, 3.0_DFP], ans=ans, tsize=tsize, massMat=massMat, &
    ipiv=ipiv, funcValue=samples, onlyFaceBubble=.FALSE., &
    tVertices=2_I4B)
  CALL OK(tsize .EQ. 2_I4B, "array constructor: tsize")
  CALL OK(ALL(ABS(ans - [1.0_DFP, 3.0_DFP]) .LT. tol), &
          "array constructor: nodal values")
END BLOCK

! Test 2: func is an expression of the vertex coordinates
BLOCK
  CALL obj%GetFacetDOFValue( &
    elemsd=shapes, facetElemsd=facets, geoElemsd=geoShapes, &
    geoFacetElemsd=geoFacets, xij=xij, localFaceNumber=1_I4B, &
    func=2.0_DFP * xij(1, 1:2) + 1.0_DFP, ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, funcValue=samples, &
    onlyFaceBubble=.FALSE., tVertices=2_I4B)
  CALL OK(ALL(ABS(ans - [1.0_DFP, 3.0_DFP]) .LT. tol), &
          "expression: nodal values")
END BLOCK

CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
IF (ALLOCATED(samples)) DEALLOCATE (samples)
END PROGRAM main
