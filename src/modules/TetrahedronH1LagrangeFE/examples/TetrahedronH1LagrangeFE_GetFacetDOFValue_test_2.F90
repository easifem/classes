!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: GetFacetDOFValue follows the face orientation from order 4
!
! The cell is a skewed tetrahedron. The function is
! f = (1 + x + 2y - z)**p, a polynomial of the cell order p, so the
! projection on a face is exact. Each face gets the global node numbers
! 1, 2 and 3 in all six ways. FaceShapeMetaData_Triangle gives the face
! orientation, as the mesh does. The global DOFs of the face are the
! interior nodes of a triangle whose corners are sorted by global node
! number. For orders 4 and 5 the test checks:
!
! - Test 1: with only the face bubble, DOF k is f at interior node k of
!   that triangle, for every face and every orientation.
! - Test 2: the unit constant gives ones.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTriangle_Method, ONLY: FaceShapeMetaData_Triangle
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: FE_ => TetrahedronH1LagrangeFE_
USE TetrahedronInterpolationUtility, ONLY: FacetConnectivity_Tetrahedron
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: c(3) = [1.0_DFP, 2.0_DFP, -1.0_DFP]
INTEGER(I4B), PARAMETER :: gnum(3, 6) = RESHAPE( &
                           [1, 2, 3, 1, 3, 2, 2, 1, 3, 2, 3, 1, 3, 1, 2, &
                            3, 2, 1], [3, 6])
TYPE(FE_) :: obj, geo
TYPE(UserFunction_) :: func
TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
TYPE(QuadraturePoint_) :: quad, facetQuad
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
REAL(DFP) :: xij(3, 4), massMat(30, 30), funcValue(400), ans(30), &
             nodes(3, 30)
INTEGER(I4B) :: ipiv(30), faceCon(3, 4), faceOrient(3, 4), face(3), &
                sorted(3), orient(3), pos(3), p, iface, ig, tsize, nrow, &
                ncol, nIn, k
LOGICAL :: isok1, isok2
CHARACTER(:), ALLOCATABLE :: msg

CALL e%SetQuietMode(math%yes)

xij(:, 1) = [0.1_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 2) = [2.0_DFP, 0.2_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP, 0.3_DFP]
xij(:, 4) = [0.2_DFP, 0.1_DFP, 3.0_DFP]
faceCon = FacetConnectivity_Tetrahedron(baseInterpol="LAGRANGE", &
                                        baseContinuity="H1")

funcptr => F
CALL func%Initiate(name="f", returnType=fevaropt%scalar, &
                   argType=fevaropt%space, numArgs=4_I4B, numReturns=1_I4B)
CALL func%SetScalarFunctionPointer(funcptr)

CALL geo%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

DO p = 4, 5
  msg = "order "//ToString(p)//": "
  nIn = (p - 1) * (p - 2) / 2
  CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=p, ipType=TypeInterpolationOpt%Equidistance, &
                    quadratureIsHomogeneous=.TRUE., &
                    quadratureIsOrder=.TRUE., quadratureOrder=[2 * p])
  isok1 = .TRUE.
  isok2 = .TRUE.

  DO ig = 1, 6
    face = gnum(:, ig)
    orient = 0
    CALL FaceShapeMetaData_Triangle(face=face, sorted_face=sorted, &
                                    faceOrient=orient)
    DO iface = 1, 4
      faceOrient(:, iface) = orient
    END DO
    CALL obj%SetOrientation(cellOrient=[1, 1, 1], faceOrient=faceOrient, &
                            edgeOrient=[1, 1, 1, 1, 1, 1], tCell=3_I4B, &
                            tFace=4_I4B, tEdge=6_I4B, errCheck=.TRUE.)

    ! positions in the listing, smallest global number first
    DO k = 1, 3
      pos(k) = FINDLOC(face, k, dim=1)
    END DO

    DO iface = 1, 4
      CALL obj%GetGlobalFacetElemShapeData2( &
        geofeptr=geo, elemsd=elemsd, facetElemsd=facetElemsd, &
        geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, &
        localFaceNumber=iface, quad=quad, facetQuad=facetQuad, xij=xij)

      CALL InterpolationPoint_Triangle_( &
        order=p, ipType=TypeInterpolationOpt%Equidistance, ans=nodes, &
        nrow=nrow, ncol=ncol, layout="VEFC", &
        xij=xij(:, faceCon(pos, iface)))

      ! Test 1: only the face bubble
      CALL obj%GetFacetDOFValue( &
        elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, times=0.0_DFP, &
        localFaceNumber=iface, func=func, ans=ans, tsize=tsize, &
        massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
        onlyFaceBubble=math%yes)
      isok1 = isok1 .AND. (tsize .EQ. nIn)
      DO k = 1, nIn
        isok1 = isok1 .AND. &
                ABS(ans(k) - Fx(nodes(:, ncol - nIn + k))) .LT. tol
      END DO

      ! Test 2: the unit constant
      CALL obj%GetFacetDOFValue( &
        elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, &
        localFaceNumber=iface, ans=ans, tsize=tsize, massMat=massMat, &
        ipiv=ipiv, funcValue=funcValue, onlyFaceBubble=math%yes)
      isok2 = isok2 .AND. (tsize .EQ. nIn)
      isok2 = isok2 .AND. ALL(ABS(ans(1:tsize) - 1.0_DFP) .LT. tol)
    END DO
  END DO

  CALL OK(isok1, msg//"face bubble in global order")
  CALL OK(isok2, msg//"unit constant gives ones")
  CALL obj%DEALLOCATE()
END DO

CALL geo%DEALLOCATE()
CALL func%DEALLOCATE()

CONTAINS

FUNCTION Fx(x) RESULT(res)
  REAL(DFP), INTENT(IN) :: x(3)
  REAL(DFP) :: res
  res = (1.0_DFP + DOT_PRODUCT(c, x))**p
END FUNCTION Fx

SUBROUTINE F(args, nargs, val)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: val
  val = Fx(args(1:3))
END SUBROUTINE F

END PROGRAM main
