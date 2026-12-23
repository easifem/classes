!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: GetFacetDOFValue on the six faces of a hexahedron
!
! The cell is a skewed hexahedron, so its faces are bilinear. The
! function is f = (1 + x + 2y - z)**d. On a face it has degree d in each
! face direction, so the projection on a face of orders at least d is
! exact. For orders p = 1 to 4, with d = p, and each face the test
! checks:
!
! - Test 1: with all functions of the face, the coefficients equal f at
!   the equidistant nodes of the face quadrangle, in its VEFC order. The
!   face vertices are taken in the order of
!   FacetConnectivity_Hexahedron.
! - Test 2: with only the face bubble, the routine returns
!   (p - 1)**2 DOFs. DOF k equals f at the interpolation point of the
!   cell that is interior node k of the face block. So the DOFs follow
!   the local order of the cell.
! - Test 3: the unit constant gives ones, with and without the face
!   bubble option.
!
! Test 4 sets the orders 2, 3 and 4 in x, y and z and uses d = 2. It
! repeats Test 2 and Test 3. A face spanning orders a and b has
! (a - 1)(b - 1) DOFs inside.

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
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE QuadrangleInterpolationUtility, ONLY: InterpolationPoint_Quadrangle_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: c(3) = [1.0_DFP, 2.0_DFP, -1.0_DFP]
INTEGER(I4B), PARAMETER :: equi = TypeInterpolationOpt%Equidistance
INTEGER(I4B), PARAMETER :: faceAxis(2, 6) = RESHAPE( &
                           [2, 1, 1, 2, 3, 2, 2, 3, 1, 3, 1, 3], [2, 6])
INTEGER(I4B), PARAMETER :: edgeAxis(12) = [1, 2, 3, 2, 3, 1, 3, 3, 1, 2, &
                                           2, 1]
TYPE(FE_) :: obj, geo
TYPE(UserFunction_) :: func
TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
TYPE(QuadraturePoint_) :: quad, facetQuad
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
REAL(DFP) :: xij(3, 8), massMat(30, 30), funcValue(400), ans(30), &
             nodes(3, 25), points(3, 125), xf(3, 4)
INTEGER(I4B) :: ipiv(30), faceCon(4, 6), p, deg, ord(3)
LOGICAL :: isok1, isok2, isok3
CHARACTER(:), ALLOCATABLE :: msg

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

DO p = 1, 4
  msg = "order "//ToString(p)//": "
  ord = p
  deg = p
  CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=p, ipType=equi, quadratureIsHomogeneous=.TRUE., &
                    quadratureIsOrder=.TRUE., quadratureOrder=[2 * p])
  CALL CheckFaces(isAllFunctions=.TRUE.)
  CALL OK(isok1, msg//"all functions of the face")
  CALL OK(isok2, msg//"face bubble in the order of the cell")
  CALL OK(isok3, msg//"unit constant gives ones")
  IF (p .LT. 4) CALL obj%DEALLOCATE()
END DO

! Test 4: orders 2, 3 and 4
ord = [2, 3, 4]
deg = 2
CALL obj%SetOrder(anisoOrder=ord)
CALL CheckFaces(isAllFunctions=.FALSE.)
CALL OK(isok2, "orders 2, 3, 4: face bubble in the order of the cell")
CALL OK(isok3, "orders 2, 3, 4: unit constant gives ones")

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()
CALL func%DEALLOCATE()
IF (ALLOCATED(msg)) DEALLOCATE (msg)

CONTAINS

SUBROUTINE CheckFaces(isAllFunctions)
  LOGICAL, INTENT(IN) :: isAllFunctions
  INTEGER(I4B) :: iface, tsize, nrow, ncol, k, offset, nin, nall

  isok1 = .TRUE.
  isok2 = .TRUE.
  isok3 = .TRUE.

  ! Interpolation points of the cell, in its local order
  CALL obj%GetInterpolationPoints(xij=xij, ans=points, nrow=nrow, &
                                  ncol=ncol, order=ord, ipType=[equi])

  ! The face blocks start after the vertices and the edges
  offset = 8 + SUM(ord(edgeAxis) - 1)

  DO iface = 1, 6
    nin = (ord(faceAxis(1, iface)) - 1) * (ord(faceAxis(2, iface)) - 1)
    nall = (ord(faceAxis(1, iface)) + 1) * (ord(faceAxis(2, iface)) + 1)

    CALL obj%GetGlobalFacetElemShapeData2( &
      geofeptr=geo, elemsd=elemsd, facetElemsd=facetElemsd, &
      geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, &
      localFaceNumber=iface, quad=quad, facetQuad=facetQuad, xij=xij)

    ! Test 1: all functions of the face
    IF (isAllFunctions) THEN
      xf = xij(:, faceCon(:, iface))
      CALL InterpolationPoint_Quadrangle_( &
        order=p, ipType=equi, ans=nodes, nrow=nrow, ncol=ncol, &
        layout="VEFC", xij=xf)
      CALL obj%GetFacetDOFValue( &
        elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, times=0.0_DFP, &
        localFaceNumber=iface, func=func, ans=ans, tsize=tsize, &
        massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
        onlyFaceBubble=math%no)
      isok1 = isok1 .AND. (tsize .EQ. ncol) .AND. (ncol .EQ. nall)
      DO k = 1, MIN(tsize, ncol)
        isok1 = isok1 .AND. ABS(ans(k) - Fx(nodes(:, k))) .LT. tol
      END DO
    END IF

    ! Test 2: only the face bubble, in the order of the cell
    CALL obj%GetFacetDOFValue( &
      elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, times=0.0_DFP, &
      localFaceNumber=iface, func=func, ans=ans, tsize=tsize, &
      massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
      onlyFaceBubble=math%yes)
    isok2 = isok2 .AND. (tsize .EQ. nin)
    DO k = 1, MIN(tsize, nin)
      isok2 = isok2 .AND. &
              ABS(ans(k) - Fx(points(:, offset + k))) .LT. tol
    END DO

    ! Test 3: the unit constant
    CALL obj%GetFacetDOFValue( &
      elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, &
      localFaceNumber=iface, ans=ans, tsize=tsize, massMat=massMat, &
      ipiv=ipiv, funcValue=funcValue, onlyFaceBubble=math%no)
    isok3 = isok3 .AND. (tsize .EQ. nall)
    isok3 = isok3 .AND. ALL(ABS(ans(1:tsize) - 1.0_DFP) .LT. tol)
    CALL obj%GetFacetDOFValue( &
      elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, &
      localFaceNumber=iface, ans=ans, tsize=tsize, massMat=massMat, &
      ipiv=ipiv, funcValue=funcValue, onlyFaceBubble=math%yes)
    isok3 = isok3 .AND. (tsize .EQ. nin)
    isok3 = isok3 .AND. ALL(ABS(ans(1:tsize) - 1.0_DFP) .LT. tol)

    offset = offset + nin
  END DO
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
