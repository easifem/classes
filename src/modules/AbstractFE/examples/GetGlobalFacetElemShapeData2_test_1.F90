!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Prepare and map the shape data of one edge in one call
!
! GetGlobalFacetElemShapeData2 builds the facet quadrature, evaluates the
! local shape data of the element and of the geometry, and maps them to
! the physical cell. The cell is the right triangle with legs of length
! 2. Edge 2 is the hypotenuse x + y = 2 with length 2*sqrt(2) and unit
! outward normal (1,1)/sqrt(2).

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
TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: xij(2, 3)
INTEGER(I4B) :: nips
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])
CALL geometry%Copy(obj)

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [2.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 2.0_DFP]

CALL obj%GetGlobalFacetElemShapeData2( &
  geofeptr=geometry, elemsd=elemsd, facetElemsd=facetElemsd, &
  geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, &
  localFaceNumber=2_I4B, quad=quad, facetQuad=facetQuad, xij=xij)
nips = facetElemsd%nips

! Test 1: the facet quadrature is built
BLOCK
  CALL OK(nips .EQ. SIZE(facetQuad%points, 2), "facet quadrature built")
  CALL OK(elemsd%nips .EQ. nips, "cell trace uses the same points")
END BLOCK

! Test 2: length of the hypotenuse
BLOCK
  CALL OK(ABS(SUM(facetElemsd%ws(1:nips) * facetElemsd%js(1:nips)) - &
              2.0_DFP * SQRT(2.0_DFP)) .LT. tol, "length is 2*sqrt(2)")
END BLOCK

! Test 3: points on the hypotenuse
BLOCK
  CALL OK(ALL(ABS(facetElemsd%coord(1, 1:nips) + &
                  facetElemsd%coord(2, 1:nips) - 2.0_DFP) .LT. tol), &
          "facet points on x + y = 2")
  CALL OK(ALL(ABS(elemsd%coord(1, 1:nips) + &
                  elemsd%coord(2, 1:nips) - 2.0_DFP) .LT. tol), &
          "cell trace points on x + y = 2")
END BLOCK

! Test 4: unit outward normal
BLOCK
  CALL OK(ALL(ABS(facetElemsd%normal(1, 1:nips) - &
                  1.0_DFP / SQRT(2.0_DFP)) .LT. tol) .AND. &
          ALL(ABS(facetElemsd%normal(2, 1:nips) - &
                  1.0_DFP / SQRT(2.0_DFP)) .LT. tol), &
          "normal is (1,1)/sqrt(2)")
END BLOCK

CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
END PROGRAM main
