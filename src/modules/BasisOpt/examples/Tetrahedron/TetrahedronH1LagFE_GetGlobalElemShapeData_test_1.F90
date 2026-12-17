!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Physical shape data of a tetrahedron and of its faces
!
! The cell is an affine tetrahedron. The solution is quadratic and the
! geometry is linear.
!
! - Test 1: physical gradients add up to zero and reproduce the gradient
!   of a linear function; the weights times the Jacobian add up to the
!   volume.
! - Test 2: for each face, the normal has unit length and points out of
!   the cell; the weights times the Jacobian add up to the face area.
! - Test 3: a cubic element with edge 1 reversed swaps the two interior
!   functions of edge 1.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: FacetConnectivity_Tetrahedron
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
TYPE(BasisOpt_) :: obj, geo
TYPE(ElemShapeData_) :: shapes, geoShapes, facets, geoFacets
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: xij(3, 4)

CALL e%SetQuietMode(math%yes)

xij(:, 1) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 2) = [3.0_DFP, 0.5_DFP, 0.0_DFP]
xij(:, 3) = [1.5_DFP, 2.0_DFP, 0.5_DFP]
xij(:, 4) = [1.2_DFP, 0.4_DFP, 1.5_DFP]

CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])
CALL geo%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])

! Test 1: cell
BLOCK
  REAL(DFP), PARAMETER :: c(3) = [1.0_DFP, -2.0_DFP, 0.5_DFP]
  REAL(DFP) :: fi(10), volume
  INTEGER(I4B) :: nips, q, k
  LOGICAL :: isok

  CALL obj%Tetrahedron_GetQuadraturePoints(quad)
  CALL obj%TetrahedronH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)
  CALL geo%TetrahedronH1LagFE_GetLocalElemShapeData(elemsd=geoShapes, &
                                                    quad=quad)
  CALL obj%TetrahedronH1LagFE_GetGlobalElemShapeData( &
    xij=xij, elemsd=shapes, geoelemsd=geoShapes)
  nips = shapes%nips

  CALL OK(ALL(ABS(SUM(shapes%dNdXt(1:10, 1:3, 1:nips), DIM=1)) .LT. tol), &
          "cell: physical gradients add up to zero")

  ! The value of c.x at each node: vertices, then the edge midpoints
  fi(1:4) = MATMUL(c, xij)
  fi(5) = 0.5_DFP * (fi(1) + fi(2))
  fi(6) = 0.5_DFP * (fi(1) + fi(3))
  fi(7) = 0.5_DFP * (fi(1) + fi(4))
  fi(8) = 0.5_DFP * (fi(2) + fi(3))
  fi(9) = 0.5_DFP * (fi(2) + fi(4))
  fi(10) = 0.5_DFP * (fi(3) + fi(4))
  isok = .TRUE.
  DO q = 1, nips
    DO k = 1, 3
      isok = isok .AND. ABS(DOT_PRODUCT(fi, shapes%dNdXt(1:10, k, q)) &
                            - c(k)) .LT. tol
    END DO
  END DO
  CALL OK(isok, "cell: gradient of a linear function")

  volume = Det3(xij(:, 2) - xij(:, 1), xij(:, 3) - xij(:, 1), &
                xij(:, 4) - xij(:, 1)) / 6.0_DFP
  CALL OK(ABS(SUM(shapes%ws(1:nips) * shapes%js(1:nips)) - volume) &
          .LT. tol, "cell: weights times Jacobian give the volume")
END BLOCK

! Test 2: faces
BLOCK
  INTEGER(I4B) :: faceCon(3, 4), iface, n, q
  REAL(DFP) :: area, a(3), b(3), centroid(3), out(3)
  CHARACTER(:), ALLOCATABLE :: msg
  LOGICAL :: isok

  faceCon = FacetConnectivity_Tetrahedron(baseInterpol="LAGRANGE", &
                                          baseContinuity="H1")
  centroid = SUM(xij, DIM=2) / 4.0_DFP
  DO iface = 1, 4
    msg = "face "//ToString(iface)//": "
    CALL obj%Tetrahedron_GetFacetQuadraturePoints( &
      quad=quad, facetQuad=facetQuad, localFaceNumber=iface)
    CALL obj%TetrahedronH1LagFE_GetLocalFacetElemShapeData( &
      elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
      localFaceNumber=iface)
    CALL geo%TetrahedronH1LagFE_GetLocalFacetElemShapeData( &
      elemsd=geoShapes, facetElemsd=geoFacets, quad=quad, &
      facetQuad=facetQuad, localFaceNumber=iface)
    CALL obj%TetrahedronH1LagFE_GetGlobalFacetElemShapeData( &
      elemsd=shapes, facetElemsd=facets, localFaceNumber=iface, &
      geoElemsd=geoShapes, geoFacetElemsd=geoFacets, xij=xij)
    n = facets%nips

    a = xij(:, faceCon(2, iface)) - xij(:, faceCon(1, iface))
    b = xij(:, faceCon(3, iface)) - xij(:, faceCon(1, iface))
    area = 0.5_DFP * NORM2(Cross(a, b))
    CALL OK(ABS(SUM(facets%ws(1:n) * facets%js(1:n)) - area) .LT. tol, &
            msg//"weights times Jacobian give the area")

    out = SUM(xij(:, faceCon(:, iface)), DIM=2) / 3.0_DFP - centroid
    isok = .TRUE.
    DO q = 1, n
      isok = isok .AND. ABS(NORM2(facets%normal(1:3, q)) - 1.0_DFP) .LT. tol
      isok = isok .AND. DOT_PRODUCT(facets%normal(1:3, q), out) .GT. 0.0_DFP
    END DO
    CALL OK(isok, msg//"unit outward normal")
  END DO
END BLOCK

! Test 3: edge orientation of a cubic element
BLOCK
  TYPE(ElemShapeData_) :: flipped
  INTEGER(I4B) :: n

  CALL obj%SetIsotropicOrder(order=3_I4B)
  CALL obj%SetTotalDOF(20_I4B)
  CALL obj%Tetrahedron_GetQuadraturePoints(quad)
  CALL geo%TetrahedronH1LagFE_GetLocalElemShapeData(elemsd=geoShapes, &
                                                    quad=quad)

  CALL obj%TetrahedronH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)
  CALL obj%TetrahedronH1LagFE_GetGlobalElemShapeData( &
    xij=xij, elemsd=shapes, geoelemsd=geoShapes)

  CALL obj%SetEdgeOrientation(edgeOrient=[-1, 1, 1, 1, 1, 1], tEdge=6_I4B)
  CALL obj%TetrahedronH1LagFE_GetLocalElemShapeData(elemsd=flipped, &
                                                    quad=quad)
  CALL obj%TetrahedronH1LagFE_GetGlobalElemShapeData( &
    xij=xij, elemsd=flipped, geoelemsd=geoShapes)
  n = shapes%nips

  CALL OK(shapes%nns .EQ. 20_I4B, "edge orientation: twenty functions")
  CALL OK(ALL(ABS(flipped%N(5, 1:n) - shapes%N(6, 1:n)) .LT. tol) .AND. &
          ALL(ABS(flipped%N(6, 1:n) - shapes%N(5, 1:n)) .LT. tol), &
          "edge orientation: edge 1 functions swapped")
  CALL OK(ALL(ABS(flipped%dNdXt(5, 1:3, 1:n) - shapes%dNdXt(6, 1:3, 1:n)) &
              .LT. tol), "edge orientation: edge 1 gradients swapped")
  CALL OK(ALL(ABS(flipped%N(7:20, 1:n) - shapes%N(7:20, 1:n)) .LT. tol), &
          "edge orientation: other functions unchanged")
END BLOCK

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()

CONTAINS

PURE FUNCTION Cross(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(3), b(3)
  REAL(DFP) :: ans(3)
  ans = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), &
         a(1) * b(2) - a(2) * b(1)]
END FUNCTION Cross

PURE FUNCTION Det3(a, b, c) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(3), b(3), c(3)
  REAL(DFP) :: ans
  ans = DOT_PRODUCT(a, Cross(b, c))
END FUNCTION Det3

END PROGRAM main
