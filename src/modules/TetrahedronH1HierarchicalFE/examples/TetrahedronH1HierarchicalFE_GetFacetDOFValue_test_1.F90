!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: GetFacetDOFValue on the faces of a hierarchical tetrahedron
!
! The cell is a skewed tetrahedron with plane faces. The function is
! f = ((1 + x + 2y - z) / 4)**d, a polynomial of degree d, so the
! projection is exact if the orders of the face and of its edges are at
! least d. Then the vertex, edge and face functions times their DOFs give
! f at every point of the face. The test takes these functions from the
! shape data of the cell. So it checks the order and the signs of the
! global DOFs.
!
! Each case runs with the six orientations of a triangle on all faces,
! and with three reversed edges:
!
! - orders p = 1 to 5, with d = p,
! - separate orders 3 to 6 for the faces and 3 to 5 for the edges, d = 3.
!
! For each case the test checks:
!
! - Test 1: with only the face bubble, the routine returns
!   (p - 1)(p - 2) / 2 DOFs. Together with the vertex values and
!   GetEdgeDOFValue they give f on the face.
! - Test 2: with all functions of the face, the DOFs are the vertex
!   values, the DOFs of the edges 1-2, 2-3 and 3-1, and the DOFs of
!   Test 1.
! - Test 3: the unit constant gives one at the vertices and zero at the
!   other DOFs.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: Initiate
USE ReferenceTriangle_Method, ONLY: FaceShapeMetaData_Triangle
USE Test_Method, ONLY: OK
USE TetrahedronH1HierarchicalFE_Class, ONLY: &
  FE_ => TetrahedronH1HierarchicalFE_
USE TetrahedronInterpolationUtility, ONLY: EdgeConnectivity_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: FacetConnectivity_Tetrahedron
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: c(3) = [0.25_DFP, 0.5_DFP, -0.25_DFP]
! Corners of the biunit reference tetrahedron
REAL(DFP), PARAMETER :: corner(3, 4) = RESHAPE([ &
                        -1, -1, -1, 1, -1, -1, -1, 1, -1, -1, -1, 1], &
                        [3, 4])
! Global numbers of the face vertices, one column per orientation
INTEGER(I4B), PARAMETER :: gnum(3, 6) = RESHAPE( &
                           [1, 2, 3, 2, 3, 1, 3, 1, 2, 1, 3, 2, 3, 2, 1, &
                            2, 1, 3], [3, 6])
INTEGER(I4B), PARAMETER :: edgeOrient(6) = [-1, 1, 1, -1, 1, -1]
! Barycentric coordinates of points of a face, on its edges and inside
INTEGER(I4B), PARAMETER :: np = 8
REAL(DFP), PARAMETER :: bary(3, np) = RESHAPE( &
                        [0.0_DFP, 0.31_DFP, 0.69_DFP, &
                         0.38_DFP, 0.0_DFP, 0.62_DFP, &
                         0.83_DFP, 0.17_DFP, 0.0_DFP, &
                         0.21_DFP, 0.43_DFP, 0.36_DFP, &
                         0.74_DFP, 0.12_DFP, 0.14_DFP, &
                         0.08_DFP, 0.35_DFP, 0.57_DFP, &
                         0.15_DFP, 0.79_DFP, 0.06_DFP, &
                         0.0_DFP, 1.0_DFP, 0.0_DFP], [3, np])
TYPE(FE_) :: obj, geo
TYPE(UserFunction_) :: func
TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
TYPE(QuadraturePoint_) :: quad, facetQuad
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
REAL(DFP) :: xij(3, 4), massMat(30, 30), funcValue(400), ans(30)
INTEGER(I4B) :: ipiv(30), faceCon(3, 4), edgeCon(2, 6), p, deg, &
                faceOrder(3, 4), edgeOrder(6)

CALL e%SetQuietMode(math%yes)

xij(:, 1) = [0.1_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 2) = [2.0_DFP, 0.2_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP, 0.3_DFP]
xij(:, 4) = [0.2_DFP, 0.1_DFP, 3.0_DFP]
faceCon = FacetConnectivity_Tetrahedron(baseInterpol="HIERARCHY", &
                                        baseContinuity="H1")
edgeCon = EdgeConnectivity_Tetrahedron(baseInterpol="HIERARCHY", &
                                       baseContinuity="H1")

funcptr => F
CALL func%Initiate(name="f", returnType=fevaropt%scalar, &
                   argType=fevaropt%space, numArgs=4_I4B, numReturns=1_I4B)
CALL func%SetScalarFunctionPointer(funcptr)

CALL InitiateFE(geo, 1_I4B)

DO p = 1, 5
  faceOrder = p
  edgeOrder = p
  deg = p
  CALL InitiateFE(obj, p)
  CALL CheckFaces("order "//ToString(p)//": ")
  IF (p .LT. 5) CALL obj%DEALLOCATE()
END DO

! Separate orders
faceOrder = SPREAD([4, 6, 3, 5], 1, 3)
edgeOrder = [3, 4, 5, 5, 3, 4]
deg = 3
CALL obj%SetOrder(cellOrder=[5_I4B], faceOrder=faceOrder, &
                  edgeOrder=edgeOrder, tCell=1_I4B, tFace=4_I4B, &
                  tEdge=6_I4B, errCheck=.TRUE.)
CALL CheckFaces("separate orders: ")

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()
CALL func%DEALLOCATE()

CONTAINS

SUBROUTINE InitiateFE(fe, order)
  TYPE(FE_), INTENT(INOUT) :: fe
  INTEGER(I4B), INTENT(IN) :: order
  CALL fe%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                   baseContinuity="H1", baseInterpolation="Hierarchical", &
                   order=order, quadratureIsHomogeneous=.TRUE., &
                   quadratureIsOrder=.TRUE., quadratureOrder=[12_I4B])
  CALL fe%SetOrder(order=order)
END SUBROUTINE InitiateFE

SUBROUTINE CheckFaces(msg)
  CHARACTER(*), INTENT(IN) :: msg
  TYPE(ElemShapeData_) :: cell
  TYPE(QuadraturePoint_) :: cellQuad
  REAL(DFP) :: points(4, np), x(3, np), bubble(30), edgeVal(4, 6), &
               want(30), uh
  INTEGER(I4B) :: ig, iface, k, ii, ip, n, nin, tsize, offset, v(3), &
                  face(3), sorted(3), orient(3), faceOrient(3, 4), &
                  edge(3), edgeOffset(6), nedge(6)
  LOGICAL :: isok1, isok2, isok3

  isok1 = .TRUE.
  isok2 = .TRUE.
  isok3 = .TRUE.

  ! The cell functions are: vertices, edges, faces, cell
  nedge = edgeOrder - 1
  DO ii = 1, 6
    edgeOffset(ii) = 4 + SUM(nedge(1:ii - 1))
  END DO

  DO ig = 1, 6
    face = gnum(:, ig)
    orient = 1
    CALL FaceShapeMetaData_Triangle(face=face, sorted_face=sorted, &
                                    faceOrient=orient)
    faceOrient = SPREAD(orient, 2, 4)
    CALL obj%SetOrientation(cellOrient=[1, 1, 1], faceOrient=faceOrient, &
                            edgeOrient=edgeOrient, tCell=3_I4B, &
                            tFace=4_I4B, tEdge=6_I4B, errCheck=.TRUE.)

    DO ii = 1, 6
      CALL obj%GetEdgeDOFValue( &
        xij=xij, times=0.0_DFP, localEdgeNumber=ii, func=func, &
        ans=edgeVal(:, ii), tsize=tsize, massMat=massMat, ipiv=ipiv, &
        funcValue=funcValue)
    END DO

    offset = 4 + SUM(nedge)
    DO iface = 1, 4
      v = faceCon(:, iface)
      nin = (faceOrder(1, iface) - 1) * (faceOrder(1, iface) - 2) / 2
      DO k = 1, 3
        edge(k) = EdgeOf(v(k), v(MOD(k, 3) + 1))
      END DO

      CALL obj%GetGlobalFacetElemShapeData2( &
        geofeptr=geo, elemsd=elemsd, facetElemsd=facetElemsd, &
        geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, &
        localFaceNumber=iface, quad=quad, facetQuad=facetQuad, xij=xij)

      ! Test 1: only the face bubble
      CALL obj%GetFacetDOFValue( &
        elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, times=0.0_DFP, &
        localFaceNumber=iface, func=func, ans=bubble, tsize=tsize, &
        massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
        onlyFaceBubble=math%yes)
      isok1 = isok1 .AND. (tsize .EQ. nin)

      points = 1.0_DFP
      DO ip = 1, np
        points(1:3, ip) = MATMUL(corner(:, v), bary(:, ip))
        x(:, ip) = MATMUL(xij(:, v), bary(:, ip))
      END DO
      CALL Initiate(cellQuad, points=points)
      CALL obj%GetLocalElemShapeData(elemsd=cell, quad=cellQuad)
      DO ip = 1, np
        uh = DOT_PRODUCT(cell%N(offset + 1:offset + nin, ip), bubble(1:nin))
        DO k = 1, 3
          ii = edge(k)
          uh = uh + cell%N(v(k), ip) * Fx(xij(:, v(k))) &
               + DOT_PRODUCT(edgeVal(1:nedge(ii), ii), &
                             cell%N(edgeOffset(ii) + 1: &
                                    edgeOffset(ii) + nedge(ii), ip))
        END DO
        isok1 = isok1 .AND. ABS(uh - Fx(x(:, ip))) .LT. tol
      END DO
      offset = offset + nin

      ! Test 2: all functions of the face
      n = 3
      DO k = 1, 3
        ii = edge(k)
        want(k) = Fx(xij(:, v(k)))
        want(n + 1:n + nedge(ii)) = edgeVal(1:nedge(ii), ii)
        n = n + nedge(ii)
      END DO
      want(n + 1:n + nin) = bubble(1:nin)
      n = n + nin
      CALL obj%GetFacetDOFValue( &
        elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, times=0.0_DFP, &
        localFaceNumber=iface, func=func, ans=ans, tsize=tsize, &
        massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
        onlyFaceBubble=math%no)
      isok2 = isok2 .AND. (tsize .EQ. n)
      isok2 = isok2 .AND. ALL(ABS(ans(1:n) - want(1:n)) .LT. tol)

      ! Test 3: the unit constant
      want = 0.0_DFP
      want(1:3) = 1.0_DFP
      CALL obj%GetFacetDOFValue( &
        elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, &
        localFaceNumber=iface, ans=ans, tsize=tsize, massMat=massMat, &
        ipiv=ipiv, funcValue=funcValue, onlyFaceBubble=math%no)
      isok3 = isok3 .AND. (tsize .EQ. n)
      isok3 = isok3 .AND. ALL(ABS(ans(1:n) - want(1:n)) .LT. tol)
      ans = 1.0_DFP
      CALL obj%GetFacetDOFValue( &
        elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, &
        localFaceNumber=iface, ans=ans, tsize=tsize, massMat=massMat, &
        ipiv=ipiv, funcValue=funcValue, onlyFaceBubble=math%yes)
      isok3 = isok3 .AND. (tsize .EQ. nin)
      isok3 = isok3 .AND. ALL(ABS(ans(1:nin)) .LT. tol)
    END DO
  END DO

  CALL OK(isok1, msg//"vertex, edge and face DOFs give f on the face")
  CALL OK(isok2, msg//"all functions of the face")
  CALL OK(isok3, msg//"unit constant")
END SUBROUTINE CheckFaces

! Number of the cell edge between two vertices
PURE FUNCTION EdgeOf(a, b) RESULT(res)
  INTEGER(I4B), INTENT(IN) :: a, b
  INTEGER(I4B) :: res
  DO res = 1, 6
    IF (ALL(edgeCon(:, res) .EQ. [a, b])) RETURN
    IF (ALL(edgeCon(:, res) .EQ. [b, a])) RETURN
  END DO
END FUNCTION EdgeOf

FUNCTION Fx(x) RESULT(res)
  REAL(DFP), INTENT(IN) :: x(3)
  REAL(DFP) :: res
  res = (0.25_DFP + DOT_PRODUCT(c, x))**deg
END FUNCTION Fx

SUBROUTINE F(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = Fx(args(1:3))
END SUBROUTINE F

END PROGRAM main
