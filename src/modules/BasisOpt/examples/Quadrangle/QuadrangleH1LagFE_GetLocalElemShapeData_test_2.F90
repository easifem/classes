!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Quadrangle Lagrange shapes with a different order in x and y

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj, geometry
TYPE(ElemShapeData_) :: shapes, geoShapes, facets, isoShapes
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[6_I4B])

CALL geometry%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                       baseContinuity="H1", baseInterpolation="Lagrange", &
                       order=1_I4B, &
                       ipType=TypeInterpolationOpt%Equidistance, &
                       quadratureIsHomogeneous=math%yes, &
                       quadratureIsOrder=math%yes, quadratureOrder=[6_I4B])

CALL obj%Quadrangle_GetQuadraturePoints(quad)

! Test 1: equal orders in both directions give the isotropic basis
BLOCK
  INTEGER(I4B) :: n

  CALL obj%QuadrangleH1LagFE_GetLocalElemShapeData(elemsd=isoShapes, &
                                                   quad=quad)
  CALL obj%SetAnisotropicOrder(anisoOrder=[2_I4B, 2_I4B])
  CALL obj%QuadrangleH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)
  n = shapes%nips
  CALL OK(shapes%nns .EQ. 9_I4B, "orders (2, 2): nine functions")
  CALL OK(ALL(ABS(shapes%N(1:9, 1:n) - isoShapes%N(1:9, 1:n)) .LT. tol), &
          "orders (2, 2): same values as order 2")
  CALL OK(ALL(ABS(shapes%dNdXi(1:9, 1:2, 1:n) &
                  - isoShapes%dNdXi(1:9, 1:2, 1:n)) .LT. tol), &
          "orders (2, 2): same gradients as order 2")
END BLOCK

! Test 2: order 2 in x and 3 in y reproduces x**2 * y**3.
! The nodes are 4 vertices, then the edges, then the interior.
BLOCK
  INTEGER(I4B) :: n, ii
  REAL(DFP), PARAMETER :: a = 1.0_DFP / 3.0_DFP
  REAL(DFP), PARAMETER :: one = 1.0_DFP
  REAL(DFP), PARAMETER :: zero = 0.0_DFP
  REAL(DFP), PARAMETER :: xnode(12) = &
                        [-one, one, one, -one, zero, one, one, zero, &
                         -one, -one, zero, zero]
  REAL(DFP), PARAMETER :: ynode(12) = &
                        [-one, -one, one, one, -one, -a, a, one, &
                         a, -a, -a, a]
  REAL(DFP) :: f(12), x, y, err(3)

  CALL obj%SetAnisotropicOrder(anisoOrder=[2_I4B, 3_I4B])
  CALL obj%QuadrangleH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)
  n = shapes%nips
  CALL OK(shapes%nns .EQ. 12_I4B, "orders (2, 3): twelve functions")
  CALL OK(ALL(ABS(SUM(shapes%N(1:12, 1:n), DIM=1) - 1.0_DFP) .LT. tol), &
          "orders (2, 3): partition of unity")

  f = xnode**2 * ynode**3
  err = 0.0_DFP
  DO ii = 1, n
    x = quad%points(1, ii)
    y = quad%points(2, ii)
    err(1) = MAX(err(1), ABS(DOT_PRODUCT(shapes%N(1:12, ii), f) &
                             - x**2 * y**3))
    err(2) = MAX(err(2), ABS(DOT_PRODUCT(shapes%dNdXi(1:12, 1, ii), f) &
                             - 2.0_DFP * x * y**3))
    err(3) = MAX(err(3), ABS(DOT_PRODUCT(shapes%dNdXi(1:12, 2, ii), f) &
                             - 3.0_DFP * x**2 * y**2))
  END DO
  CALL OK(err(1) .LT. tol, "orders (2, 3): value of x**2 * y**3")
  CALL OK(err(2) .LT. tol, "orders (2, 3): x derivative of x**2 * y**3")
  CALL OK(err(3) .LT. tol, "orders (2, 3): y derivative of x**2 * y**3")
END BLOCK

! Test 3: the facet functions are the cell functions on each edge.
! Edges 1 and 3 have order 2, edges 2 and 4 have order 3.
BLOCK
  INTEGER(I4B), PARAMETER :: con(4, 4) = RESHAPE( &
                             [1, 2, 5, 0, 2, 3, 6, 7, 3, 4, 8, 0, &
                              4, 1, 9, 10], [4, 4])
  INTEGER(I4B), PARAMETER :: nns(4) = [3, 4, 3, 4]
  CHARACTER(1), PARAMETER :: label(4) = ["1", "2", "3", "4"]
  INTEGER(I4B) :: iface, m, n

  DO iface = 1, 4
    CALL obj%Quadrangle_GetFacetQuadraturePoints( &
      quad=quad, facetQuad=facetQuad, localFaceNumber=iface)
    CALL obj%QuadrangleH1LagFE_GetLocalFacetElemShapeData( &
      elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
      localFaceNumber=iface)
    m = nns(iface)
    n = facets%nips
    CALL OK(facets%nns .EQ. m, "number of functions of edge "//label(iface))
    CALL OK(ALL(ABS(facets%N(1:m, 1:n) &
                    - shapes%N(con(1:m, iface), 1:n)) .LT. tol), &
            "facet and cell functions agree on edge "//label(iface))
  END DO
END BLOCK

! Test 4: a negative orientation of edge 2 flips only its own functions
BLOCK
  INTEGER(I4B) :: orient(3, 4), n
  REAL(DFP) :: xij(2, 4)
  REAL(DFP), ALLOCATABLE :: N0(:, :)

  xij = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, &
                 1.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP], [2, 4])
  orient = 1_I4B
  orient(1, 2) = -1_I4B
  CALL obj%SetFaceOrientation(faceOrient=orient, tFace=4_I4B)

  CALL obj%Quadrangle_GetQuadraturePoints(quad)
  CALL obj%QuadrangleH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)
  CALL geometry%QuadrangleH1LagFE_GetLocalElemShapeData( &
    elemsd=geoShapes, quad=quad)
  n = shapes%nips
  N0 = shapes%N(1:12, 1:n)
  CALL obj%QuadrangleH1LagFE_GetGlobalElemShapeData( &
    elemsd=shapes, xij=xij, geoelemsd=geoShapes)
  CALL OK(ALL(ABS(shapes%N(6, 1:n) - N0(7, 1:n)) .LT. tol) .AND. &
          ALL(ABS(shapes%N(7, 1:n) - N0(6, 1:n)) .LT. tol), &
          "functions of edge 2 are flipped")
  CALL OK(ALL(ABS(shapes%N(1:5, 1:n) - N0(1:5, 1:n)) .LT. tol) .AND. &
          ALL(ABS(shapes%N(8:12, 1:n) - N0(8:12, 1:n)) .LT. tol), &
          "other functions are unchanged")
END BLOCK

CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
END PROGRAM main
