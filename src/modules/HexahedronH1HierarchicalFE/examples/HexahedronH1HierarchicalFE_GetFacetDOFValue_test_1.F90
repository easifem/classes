!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: GetFacetDOFValue on the faces of a hierarchical hexahedron
!
! The cell is a skewed hexahedron, so its faces are bilinear. The
! function is f = ((1 + x + 2y - z) / 4)**d. On a face it has degree d in
! each face direction, so the projection is exact if the orders of the
! face and of its edges are at least d. Then the vertex, edge and face
! functions times their DOFs give f at every point of the face. The test
! takes these functions from the shape data of the cell. So it checks the
! order and the signs of the global DOFs.
!
! Each case runs with the eight orientations of a quadrangle on all
! faces, and with five reversed edges:
!
! - orders p = 1 to 4, with d = p,
! - separate orders 2 to 4 for the face directions and the edges, d = 2.
!
! For each case the test checks:
!
! - Test 1: with only the face bubble, the routine returns
!   (p - 1)(q - 1) DOFs. Together with the vertex values and
!   GetEdgeDOFValue they give f on the face.
! - Test 2: with all functions of the face, the DOFs are the vertex
!   values, the DOFs of the edges 1-2, 2-3, 3-4 and 4-1, and the DOFs of
!   Test 1.
! - Test 3: the unit constant gives one at the vertices and zero at the
!   other DOFs.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronH1HierarchicalFE_Class, ONLY: FE_ => HexahedronH1HierarchicalFE_
USE HexahedronInterpolationUtility, ONLY: EdgeConnectivity_Hexahedron
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE QuadraturePoint_Method, ONLY: Initiate
USE ReferenceQuadrangle_Method, ONLY: FaceShapeMetaData_Quadrangle
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: c(3) = [0.25_DFP, 0.5_DFP, -0.25_DFP]
REAL(DFP), PARAMETER :: corner(3, 8) = RESHAPE([ &
                        -1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                        -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])
! Global numbers of the face vertices, one column per orientation
INTEGER(I4B), PARAMETER :: gnum(4, 8) = RESHAPE( &
                           [1, 2, 3, 4, 2, 3, 4, 1, 3, 4, 1, 2, 4, 1, 2, 3, &
                            1, 4, 3, 2, 4, 3, 2, 1, 3, 2, 1, 4, 2, 1, 4, 3], &
                           [4, 8])
INTEGER(I4B), PARAMETER :: edgeOrient(12) = [-1, 1, 1, -1, 1, 1, -1, 1, &
                                             1, -1, 1, -1]
! Points (s, t) of a face, on its edges and inside
INTEGER(I4B), PARAMETER :: np = 7
REAL(DFP), PARAMETER :: st(2, np) = RESHAPE( &
                        [0.0_DFP, 0.31_DFP, 1.0_DFP, 0.62_DFP, &
                         0.27_DFP, 0.0_DFP, 0.83_DFP, 1.0_DFP, &
                         0.21_DFP, 0.43_DFP, 0.74_DFP, 0.12_DFP, &
                         0.58_DFP, 0.87_DFP], [2, np])
TYPE(FE_) :: obj, geo
TYPE(UserFunction_) :: func
TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
TYPE(QuadraturePoint_) :: quad, facetQuad
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
REAL(DFP) :: xij(3, 8), massMat(30, 30), funcValue(400), ans(30)
INTEGER(I4B) :: ipiv(30), faceCon(4, 6), edgeCon(2, 12), p, deg, &
                faceOrder(3, 6), edgeOrder(12)

CALL e%SetQuietMode(math%yes)

xij(:, 1) = [0.1_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 2) = [2.0_DFP, 0.2_DFP, 0.0_DFP]
xij(:, 3) = [2.2_DFP, 1.1_DFP, 0.1_DFP]
xij(:, 4) = [0.0_DFP, 1.0_DFP, 0.3_DFP]
xij(:, 5) = [0.2_DFP, 0.1_DFP, 3.0_DFP]
xij(:, 6) = [2.1_DFP, 0.0_DFP, 2.9_DFP]
xij(:, 7) = [2.3_DFP, 1.2_DFP, 3.2_DFP]
xij(:, 8) = [0.1_DFP, 1.0_DFP, 3.1_DFP]
faceCon = FacetConnectivity_Hexahedron(baseInterpol="HIERARCHY", &
                                       baseContinuity="H1")
edgeCon = EdgeConnectivity_Hexahedron(baseInterpol="HIERARCHY", &
                                      baseContinuity="H1")

funcptr => F
CALL func%Initiate(name="f", returnType=fevaropt%scalar, &
                   argType=fevaropt%space, numArgs=4_I4B, numReturns=1_I4B)
CALL func%SetScalarFunctionPointer(funcptr)

CALL InitiateFE(geo, 1_I4B)

DO p = 1, 4
  faceOrder = p
  edgeOrder = p
  deg = p
  CALL InitiateFE(obj, p)
  CALL CheckFaces("order "//ToString(p)//": ")
  IF (p .LT. 4) CALL obj%DEALLOCATE()
END DO

! Separate orders
faceOrder(1, :) = [2, 3, 4, 3, 4, 2]
faceOrder(2, :) = [3, 2, 3, 4, 2, 4]
faceOrder(3, :) = faceOrder(1, :)
edgeOrder = [2, 3, 4, 4, 3, 2, 3, 4, 2, 3, 2, 4]
deg = 2
CALL obj%SetOrder(cellOrder=[4_I4B], faceOrder=faceOrder, &
                  edgeOrder=edgeOrder, tCell=1_I4B, tFace=6_I4B, &
                  tEdge=12_I4B, errCheck=.TRUE.)
CALL CheckFaces("separate orders: ")

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()
CALL func%DEALLOCATE()

CONTAINS

SUBROUTINE InitiateFE(fe, order)
  TYPE(FE_), INTENT(INOUT) :: fe
  INTEGER(I4B), INTENT(IN) :: order
  CALL fe%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                   baseContinuity="H1", baseInterpolation="Hierarchical", &
                   order=order, quadratureIsHomogeneous=.TRUE., &
                   quadratureIsOrder=.TRUE., quadratureOrder=[8_I4B])
  CALL fe%SetOrder(order=order)
END SUBROUTINE InitiateFE

SUBROUTINE CheckFaces(msg)
  CHARACTER(*), INTENT(IN) :: msg
  TYPE(ElemShapeData_) :: cell
  TYPE(QuadraturePoint_) :: cellQuad
  REAL(DFP) :: points(4, np), x(3, np), bubble(30), edgeVal(3, 12), &
               want(30), uh
  INTEGER(I4B) :: ig, iface, k, ii, ip, n, nin, tsize, offset, v(4), &
                  face(4), sorted(4), orient(3), faceOrient(3, 6), &
                  edge(4), edgeOffset(12), nedge(12)
  LOGICAL :: isok1, isok2, isok3

  isok1 = .TRUE.
  isok2 = .TRUE.
  isok3 = .TRUE.

  ! The cell functions are: vertices, edges, faces, cell
  nedge = edgeOrder - 1
  DO ii = 1, 12
    edgeOffset(ii) = 8 + SUM(nedge(1:ii - 1))
  END DO

  DO ig = 1, 8
    face = gnum(:, ig)
    CALL FaceShapeMetaData_Quadrangle(face=face, sorted_face=sorted, &
                                      faceOrient=orient)
    faceOrient = SPREAD(orient, 2, 6)
    CALL obj%SetOrientation(cellOrient=[1, 1, 1], faceOrient=faceOrient, &
                            edgeOrient=edgeOrient, tCell=3_I4B, &
                            tFace=6_I4B, tEdge=12_I4B, errCheck=.TRUE.)

    DO ii = 1, 12
      CALL obj%GetEdgeDOFValue( &
        xij=xij, times=0.0_DFP, localEdgeNumber=ii, func=func, &
        ans=edgeVal(:, ii), tsize=tsize, massMat=massMat, ipiv=ipiv, &
        funcValue=funcValue)
    END DO

    offset = 8 + SUM(nedge)
    DO iface = 1, 6
      v = faceCon(:, iface)
      nin = PRODUCT(faceOrder(1:2, iface) - 1)
      DO k = 1, 4
        edge(k) = EdgeOf(v(k), v(MOD(k, 4) + 1))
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
        points(1:3, ip) = Bilinear(corner(:, v), st(1, ip), st(2, ip))
        x(:, ip) = Bilinear(xij(:, v), st(1, ip), st(2, ip))
      END DO
      CALL Initiate(cellQuad, points=points)
      CALL obj%GetLocalElemShapeData(elemsd=cell, quad=cellQuad)
      DO ip = 1, np
        uh = DOT_PRODUCT(cell%N(offset + 1:offset + nin, ip), bubble(1:nin))
        DO k = 1, 4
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
      n = 4
      DO k = 1, 4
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
      want(1:4) = 1.0_DFP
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
  DO res = 1, 12
    IF (ALL(edgeCon(:, res) .EQ. [a, b])) RETURN
    IF (ALL(edgeCon(:, res) .EQ. [b, a])) RETURN
  END DO
END FUNCTION EdgeOf

! Point (s, t) of the bilinear face with the vertices x
PURE FUNCTION Bilinear(x, s, t) RESULT(res)
  REAL(DFP), INTENT(IN) :: x(3, 4), s, t
  REAL(DFP) :: res(3)
  res = (1.0_DFP - t) * ((1.0_DFP - s) * x(:, 1) + s * x(:, 2)) &
        + t * ((1.0_DFP - s) * x(:, 4) + s * x(:, 3))
END FUNCTION Bilinear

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
