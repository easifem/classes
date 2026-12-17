!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: GetFacetDOFValue on the four faces of a tetrahedron
!
! The cell is a skewed tetrahedron. The function is
! f = (1 + x + 2y - z)**p, a polynomial of the cell order p. The
! projection on a face is then exact. For orders 1, 2 and 3 and each face
! the test checks:
!
! - Test 1: with all functions of the face, the coefficients equal f at
!   the equidistant nodes of the face. The face vertices are taken in the
!   order of FacetConnectivity_Tetrahedron.
! - Test 2: with only the face bubble, the routine returns the DOFs
!   inside the face: none below order 3, and f at the centroid for
!   order 3.
! - Test 3: the unit constant gives ones, with and without the face
!   bubble option.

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
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: FE_ => TetrahedronH1LagrangeFE_
USE TetrahedronInterpolationUtility, ONLY: FacetConnectivity_Tetrahedron
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: c(3) = [1.0_DFP, 2.0_DFP, -1.0_DFP]
TYPE(FE_) :: obj, geo
TYPE(UserFunction_) :: func
TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
TYPE(QuadraturePoint_) :: quad, facetQuad
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
REAL(DFP) :: xij(3, 4), massMat(20, 20), funcValue(200), ans(20), &
             nodes(3, 10), xf(3, 3)
INTEGER(I4B) :: ipiv(20), faceCon(3, 4), p, iface, tsize, nrow, ncol, k
LOGICAL :: isok1, isok2, isok3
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

DO p = 1, 3
  msg = "order "//ToString(p)//": "
  CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=p, ipType=TypeInterpolationOpt%Equidistance, &
                    quadratureIsHomogeneous=.TRUE., &
                    quadratureIsOrder=.TRUE., quadratureOrder=[2 * p])
  isok1 = .TRUE.
  isok2 = .TRUE.
  isok3 = .TRUE.

  DO iface = 1, 4
    CALL obj%GetGlobalFacetElemShapeData2( &
      geofeptr=geo, elemsd=elemsd, facetElemsd=facetElemsd, &
      geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, &
      localFaceNumber=iface, quad=quad, facetQuad=facetQuad, xij=xij)

    xf = xij(:, faceCon(:, iface))
    CALL InterpolationPoint_Triangle_( &
      order=p, ipType=TypeInterpolationOpt%Equidistance, ans=nodes, &
      nrow=nrow, ncol=ncol, layout="VEFC", xij=xf)

    ! Test 1: all functions of the face
    CALL obj%GetFacetDOFValue( &
      elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, times=0.0_DFP, &
      localFaceNumber=iface, func=func, ans=ans, tsize=tsize, &
      massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
      onlyFaceBubble=math%no)
    isok1 = isok1 .AND. (tsize .EQ. ncol)
    DO k = 1, ncol
      isok1 = isok1 .AND. ABS(ans(k) - Fx(nodes(:, k))) .LT. tol
    END DO

    ! Test 2: only the face bubble
    CALL obj%GetFacetDOFValue( &
      elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, times=0.0_DFP, &
      localFaceNumber=iface, func=func, ans=ans, tsize=tsize, &
      massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
      onlyFaceBubble=math%yes)
    IF (p .LT. 3) THEN
      isok2 = isok2 .AND. (tsize .EQ. 0)
    ELSE
      isok2 = isok2 .AND. (tsize .EQ. 1)
      isok2 = isok2 .AND. &
              ABS(ans(1) - Fx(SUM(xf, dim=2) / 3.0_DFP)) .LT. tol
    END IF

    ! Test 3: the unit constant
    CALL obj%GetFacetDOFValue( &
      elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, &
      localFaceNumber=iface, ans=ans, tsize=tsize, massMat=massMat, &
      ipiv=ipiv, funcValue=funcValue, onlyFaceBubble=math%no)
    isok3 = isok3 .AND. (tsize .EQ. ncol)
    isok3 = isok3 .AND. ALL(ABS(ans(1:tsize) - 1.0_DFP) .LT. tol)
    CALL obj%GetFacetDOFValue( &
      elemsd=elemsd, facetElemsd=facetElemsd, xij=xij, &
      localFaceNumber=iface, ans=ans, tsize=tsize, massMat=massMat, &
      ipiv=ipiv, funcValue=funcValue, onlyFaceBubble=math%yes)
    isok3 = isok3 .AND. (tsize .EQ. MERGE(1, 0, p .EQ. 3))
    isok3 = isok3 .AND. ALL(ABS(ans(1:tsize) - 1.0_DFP) .LT. tol)
  END DO

  CALL OK(isok1, msg//"all functions of the face")
  CALL OK(isok2, msg//"face bubble only")
  CALL OK(isok3, msg//"unit constant gives ones")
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

SUBROUTINE F(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = Fx(args(1:3))
END SUBROUTINE F

END PROGRAM main
