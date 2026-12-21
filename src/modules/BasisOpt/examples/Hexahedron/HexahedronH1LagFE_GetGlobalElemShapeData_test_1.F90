!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Physical shape data of a hexahedron and of its faces
!
! The cell is a parallelepiped, the image of the biunit cube under the
! affine map x = b + A xi. The solution is quadratic and the geometry is
! trilinear.
!
! - Test 1: physical gradients add up to zero and reproduce the gradient
!   of a linear function; the weights times the Jacobian add up to the
!   volume 8 det(A).
! - Test 2: for each face, the normal has unit length and points out of
!   the cell; the weights times the Jacobian add up to the face area.
! - Test 3: a cubic element with edges 1 and 6 reversed swaps the two
!   interior functions of each of these edges.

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
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE HexahedronInterpolationUtility, ONLY: InterpolationPoint_Hexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
INTEGER(I4B), PARAMETER :: equi = TypeInterpolationOpt%Equidistance
REAL(DFP), PARAMETER :: amat(3, 3) = RESHAPE([ &
                        1.0_DFP, 0.0_DFP, 0.1_DFP, &
                        0.2_DFP, 0.8_DFP, 0.0_DFP, &
                        0.1_DFP, 0.3_DFP, 1.5_DFP], [3, 3])
REAL(DFP), PARAMETER :: bvec(3) = [1.0_DFP, 0.0_DFP, 0.5_DFP]
TYPE(BasisOpt_) :: obj, geo
TYPE(ElemShapeData_) :: shapes, geoShapes, facets, geoFacets
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: ref(3, 8), xij(3, 8)
INTEGER(I4B) :: nrow, ncol, ii

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, ipType=equi, &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])
CALL geo%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=equi, &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])

CALL obj%GetRefElemCoord(ans=ref, nrow=nrow, ncol=ncol)
DO ii = 1, 8
  xij(:, ii) = bvec + MATMUL(amat, ref(:, ii))
END DO

! Test 1: cell
BLOCK
  REAL(DFP), PARAMETER :: c(3) = [1.0_DFP, -2.0_DFP, 0.5_DFP]
  REAL(DFP) :: nodes(3, 27), fi(27), volume
  INTEGER(I4B) :: nips, q, k
  LOGICAL :: isok

  CALL obj%Hexahedron_GetQuadraturePoints(quad)
  CALL obj%HexahedronH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)
  CALL geo%HexahedronH1LagFE_GetLocalElemShapeData(elemsd=geoShapes, &
                                                   quad=quad)
  CALL obj%HexahedronH1LagFE_GetGlobalElemShapeData( &
    xij=xij, elemsd=shapes, geoelemsd=geoShapes)
  nips = shapes%nips

  CALL OK(ALL(ABS(SUM(shapes%dNdXt(1:27, 1:3, 1:nips), DIM=1)) .LT. tol), &
          "cell: physical gradients add up to zero")

  ! The value of c.x at each physical node
  CALL InterpolationPoint_Hexahedron_( &
    p=2, q=2, r=2, ipType1=equi, ipType2=equi, ipType3=equi, ans=nodes, &
    nrow=nrow, ncol=ncol, layout="VEFC", xij=xij)
  fi = MATMUL(c, nodes)

  isok = .TRUE.
  DO q = 1, nips
    DO k = 1, 3
      isok = isok .AND. ABS(DOT_PRODUCT(fi, shapes%dNdXt(1:27, k, q)) &
                            - c(k)) .LT. tol
    END DO
  END DO
  CALL OK(isok, "cell: gradient of a linear function")

  volume = 8.0_DFP * Det3(amat(:, 1), amat(:, 2), amat(:, 3))
  CALL OK(ABS(SUM(shapes%ws(1:nips) * shapes%js(1:nips)) - volume) &
          .LT. tol, "cell: weights times Jacobian give the volume")
END BLOCK

! Test 2: faces
BLOCK
  INTEGER(I4B) :: faceCon(4, 6), iface, n, q
  REAL(DFP) :: area, a(3), b(3), centroid(3), out(3)
  CHARACTER(:), ALLOCATABLE :: msg
  LOGICAL :: isok

  faceCon = FacetConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
                                         baseContinuity="H1")
  centroid = SUM(xij, DIM=2) / 8.0_DFP
  DO iface = 1, 6
    msg = "face "//ToString(iface)//": "
    CALL obj%Hexahedron_GetFacetQuadraturePoints( &
      quad=quad, facetQuad=facetQuad, localFaceNumber=iface)
    CALL obj%HexahedronH1LagFE_GetLocalFacetElemShapeData( &
      elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
      localFaceNumber=iface)
    CALL geo%HexahedronH1LagFE_GetLocalFacetElemShapeData( &
      elemsd=geoShapes, facetElemsd=geoFacets, quad=quad, &
      facetQuad=facetQuad, localFaceNumber=iface)
    CALL obj%HexahedronH1LagFE_GetGlobalFacetElemShapeData( &
      elemsd=shapes, facetElemsd=facets, localFaceNumber=iface, &
      geoElemsd=geoShapes, geoFacetElemsd=geoFacets, xij=xij)
    n = facets%nips

    ! A face of a parallelepiped is a parallelogram
    a = xij(:, faceCon(2, iface)) - xij(:, faceCon(1, iface))
    b = xij(:, faceCon(4, iface)) - xij(:, faceCon(1, iface))
    area = NORM2(Cross(a, b))
    CALL OK(ABS(SUM(facets%ws(1:n) * facets%js(1:n)) - area) .LT. tol, &
            msg//"weights times Jacobian give the area")

    out = SUM(xij(:, faceCon(:, iface)), DIM=2) / 4.0_DFP - centroid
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
  INTEGER(I4B) :: n, edgeOrient(12)

  CALL obj%SetIsotropicOrder(order=3_I4B)
  CALL obj%Hexahedron_GetQuadraturePoints(quad)
  CALL geo%HexahedronH1LagFE_GetLocalElemShapeData(elemsd=geoShapes, &
                                                   quad=quad)

  CALL obj%HexahedronH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)
  CALL obj%HexahedronH1LagFE_GetGlobalElemShapeData( &
    xij=xij, elemsd=shapes, geoelemsd=geoShapes)

  edgeOrient = 1
  edgeOrient(1) = -1
  edgeOrient(6) = -1
  CALL obj%SetEdgeOrientation(edgeOrient=edgeOrient, tEdge=12_I4B)
  CALL obj%HexahedronH1LagFE_GetLocalElemShapeData(elemsd=flipped, &
                                                   quad=quad)
  CALL obj%HexahedronH1LagFE_GetGlobalElemShapeData( &
    xij=xij, elemsd=flipped, geoelemsd=geoShapes)
  n = shapes%nips

  ! Edge k has the functions 8 + 2k - 1 and 8 + 2k
  CALL OK(shapes%nns .EQ. 64_I4B, "edge orientation: 64 functions")
  CALL OK(ALL(ABS(flipped%N(9, 1:n) - shapes%N(10, 1:n)) .LT. tol) .AND. &
          ALL(ABS(flipped%N(10, 1:n) - shapes%N(9, 1:n)) .LT. tol), &
          "edge orientation: edge 1 functions swapped")
  CALL OK(ALL(ABS(flipped%N(19, 1:n) - shapes%N(20, 1:n)) .LT. tol) .AND. &
          ALL(ABS(flipped%N(20, 1:n) - shapes%N(19, 1:n)) .LT. tol), &
          "edge orientation: edge 6 functions swapped")
  CALL OK(ALL(ABS(flipped%dNdXt(9, 1:3, 1:n) - shapes%dNdXt(10, 1:3, 1:n)) &
              .LT. tol), "edge orientation: edge 1 gradients swapped")
  CALL OK(ALL(ABS(flipped%N(11:18, 1:n) - shapes%N(11:18, 1:n)) .LT. tol) &
          .AND. ALL(ABS(flipped%N(21:64, 1:n) - shapes%N(21:64, 1:n)) &
                    .LT. tol), "edge orientation: other functions unchanged")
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
