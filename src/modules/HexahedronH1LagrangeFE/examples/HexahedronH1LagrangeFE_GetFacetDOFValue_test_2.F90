!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: GetFacetDOFValue follows the face orientation from order 3
!
! The cell is a skewed hexahedron. The function is
! f = (1 + x + 2y - z)**d. It has degree d in each face direction, so the
! projection on a face of orders at least d is exact. Each face gets the
! global node numbers 1 to 4 in 8 ways, one for each orientation of a
! quadrangle. FaceShapeMetaData_Quadrangle gives the face orientation, as
! the mesh does. The global DOFs of the face are the interior nodes of a
! quadrangle. Its first corner has the smallest global number, and the
! second is the neighbour with the smaller number.
!
! The test runs with the orders 3, 4 and (2, 3, 4), and d is the lowest
! order. It checks:
!
! - Test 1: with only the face bubble, DOF k is f at interior node k of
!   that quadrangle, for every face and every orientation.
! - Test 2: the unit constant gives ones.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE QuadrangleInterpolationUtility, ONLY: InterpolationPoint_Quadrangle_
USE ReferenceQuadrangle_Method, ONLY: FaceShapeMetaData_Quadrangle
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: c(3) = [1.0_DFP, 2.0_DFP, -1.0_DFP]
INTEGER(I4B), PARAMETER :: equi = TypeInterpolationOpt%Equidistance
INTEGER(I4B), PARAMETER :: faceAxis(2, 6) = RESHAPE( &
                           [2, 1, 1, 2, 3, 2, 2, 3, 1, 3, 1, 3], [2, 6])
INTEGER(I4B), PARAMETER :: gnum(4, 8) = RESHAPE( &
                           [1, 2, 3, 4, 2, 3, 4, 1, 3, 4, 1, 2, 4, 1, 2, 3, &
                            1, 4, 3, 2, 4, 3, 2, 1, 3, 2, 1, 4, 2, 1, 4, 3], &
                           [4, 8])
TYPE(FE_) :: obj, geo
TYPE(UserFunction_) :: func
TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
TYPE(QuadraturePoint_) :: quad, facetQuad
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
REAL(DFP) :: xij(3, 8), massMat(30, 30), funcValue(400), ans(30), &
             nodes(3, 25)
INTEGER(I4B) :: ipiv(30), faceCon(4, 6), deg

CALL e%SetQuietMode(math%yes)

xij(:, 1) = [0.1_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 2) = [2.0_DFP, 0.2_DFP, 0.0_DFP]
xij(:, 3) = [2.2_DFP, 1.1_DFP, 0.1_DFP]
xij(:, 4) = [0.0_DFP, 1.0_DFP, 0.3_DFP]
xij(:, 5) = [0.2_DFP, 0.1_DFP, 3.0_DFP]
xij(:, 6) = [2.1_DFP, 0.0_DFP, 2.9_DFP]
xij(:, 7) = [2.3_DFP, 1.2_DFP, 3.2_DFP]
xij(:, 8) = [0.1_DFP, 1.0_DFP, 3.1_DFP]
faceCon = FacetConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
                                       baseContinuity="H1")

funcptr => F
CALL func%Initiate(name="f", returnType=fevaropt%scalar, &
                   argType=fevaropt%space, numArgs=4_I4B, numReturns=1_I4B)
CALL func%SetScalarFunctionPointer(funcptr)

CALL geo%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=equi, quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[8_I4B])

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=4_I4B, ipType=equi, quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[8_I4B])

CALL CheckFaces([3, 3, 3], "order 3: ")
CALL CheckFaces([4, 4, 4], "order 4: ")
CALL CheckFaces([2, 3, 4], "orders 2, 3, 4: ")

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()
CALL func%DEALLOCATE()

CONTAINS

SUBROUTINE CheckFaces(ord, msg)
  INTEGER(I4B), INTENT(IN) :: ord(3)
  CHARACTER(*), INTENT(IN) :: msg
  INTEGER(I4B) :: iface, ig, tsize, nrow, ncol, k, nin, a, b, face(4), &
                  sorted(4), orient(3), faceOrient(3, 6), pos(4), &
                  edgeOrient(12)
  LOGICAL :: isok1, isok2

  deg = MINVAL(ord)
  edgeOrient = 1
  isok1 = .TRUE.
  isok2 = .TRUE.
  CALL obj%SetOrder(anisoOrder=ord)

  DO ig = 1, 8
    face = gnum(:, ig)
    CALL FaceShapeMetaData_Quadrangle(face=face, sorted_face=sorted, &
                                      faceOrient=orient)
    DO iface = 1, 6
      faceOrient(:, iface) = orient
    END DO
    CALL obj%SetOrientation(cellOrient=[1, 1, 1], faceOrient=faceOrient, &
                            edgeOrient=edgeOrient, tCell=3_I4B, &
                            tFace=6_I4B, tEdge=12_I4B, errCheck=.TRUE.)

    ! Positions of the global corners in the listing
    pos(1) = FINDLOC(face, 1, dim=1)
    pos(2) = MODULO(pos(1), 4) + 1
    pos(3) = MODULO(pos(1) + 1, 4) + 1
    pos(4) = MODULO(pos(1) + 2, 4) + 1
    IF (face(pos(2)) .GT. face(pos(4))) pos([2, 4]) = pos([4, 2])

    DO iface = 1, 6
      nin = PRODUCT(ord(faceAxis(:, iface)) - 1)

      ! Positions 1-2 and 3-4 lie along face direction 1
      a = ord(faceAxis(1, iface))
      b = ord(faceAxis(2, iface))
      IF ((pos(1) + pos(2) .NE. 3) .AND. (pos(1) + pos(2) .NE. 7)) THEN
        a = ord(faceAxis(2, iface))
        b = ord(faceAxis(1, iface))
      END IF
      CALL InterpolationPoint_Quadrangle_( &
        p=a, q=b, ipType1=equi, ipType2=equi, ans=nodes, nrow=nrow, &
        ncol=ncol, layout="VEFC", xij=xij(:, faceCon(pos, iface)))

      CALL obj%GetGlobalFacetElemShapeData2( &
        geofeptr=geo, elemsd=elemsd, facetElemsd=facetElemsd, &
        geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, &
        localFaceNumber=iface, quad=quad, facetQuad=facetQuad, xij=xij)

      ! Test 1: only the face bubble
      CALL obj%GetFacetDOFValue( &
        elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, times=0.0_DFP, &
        localFaceNumber=iface, func=func, ans=ans, tsize=tsize, &
        massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
        onlyFaceBubble=math%yes)
      isok1 = isok1 .AND. (tsize .EQ. nin)
      DO k = 1, MIN(tsize, nin)
        isok1 = isok1 .AND. &
                ABS(ans(k) - Fx(nodes(:, ncol - nin + k))) .LT. tol
      END DO

      ! Test 2: the unit constant
      CALL obj%GetFacetDOFValue( &
        elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, &
        localFaceNumber=iface, ans=ans, tsize=tsize, massMat=massMat, &
        ipiv=ipiv, funcValue=funcValue, onlyFaceBubble=math%yes)
      isok2 = isok2 .AND. (tsize .EQ. nin)
      isok2 = isok2 .AND. ALL(ABS(ans(1:tsize) - 1.0_DFP) .LT. tol)
    END DO
  END DO

  CALL OK(isok1, msg//"face bubble in global order")
  CALL OK(isok2, msg//"unit constant gives ones")
END SUBROUTINE CheckFaces

FUNCTION Fx(x) RESULT(res)
  REAL(DFP), INTENT(IN) :: x(3)
  REAL(DFP) :: res
  res = (1.0_DFP + DOT_PRODUCT(c, x))**deg
END FUNCTION Fx

SUBROUTINE F(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = Fx(args(1:3))
END SUBROUTINE F

END PROGRAM main
