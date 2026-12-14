!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetFacetDOFValue (space-time function) of QuadrangleH1FE_
!   with onlyFaceBubble false
!
! Same setup as QuadrangleH1LagrangeFE_SpaceTimeFacet_test_2, but with
! onlyFaceBubble = .FALSE. Space and time are cubic Lagrange. The
! functions u = (1 + t)(x^2 + y^2) and u = 2 lie in the discrete space.
! The routine returns all DOFs, so SUM(ans(i, a) N_i T_a) must equal u
! at every space-time quadrature point.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: Display
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LineH1LagrangeFE_Class, ONLY: LineH1LagrangeFE_
USE QuadrangleH1LagrangeFE_Class, ONLY: QuadrangleH1LagrangeFE_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [1.0_DFP, 1.5_DFP]
TYPE(QuadrangleH1LagrangeFE_) :: obj, geometry
TYPE(LineH1LagrangeFE_) :: timeFE, timeGeometry
TYPE(UserFunction_) :: func
TYPE(ElemShapeData_) :: shapes, facets, geoShapes, geoFacets
TYPE(ElemShapeData_) :: timeShapes, geoTimeShapes
TYPE(QuadraturePoint_) :: quad, facetQuad, timeQuad
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcPtr
REAL(DFP) :: xij(2, 4), timeCoords(1, 2)
REAL(DFP) :: ans(4, 4), massMat(16, 16), samples(100, 100), temp(16)
INTEGER(I4B) :: ipiv(16), r1, r2, c1, c2

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., &
                  quadratureOrder=[4_I4B])

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP]
xij(:, 3) = [1.0_DFP, 1.0_DFP]
xij(:, 4) = [0.0_DFP, 1.0_DFP]

CALL geometry%Copy(obj)
CALL obj%SetOrder(order=3_I4B)
CALL obj%SetQuadratureOrder(order1=8_I4B)
CALL obj%GetGlobalFacetElemShapeData2(geofeptr=geometry, &
                                      elemsd=shapes, facetElemsd=facets, &
                                      geoElemsd=geoShapes, &
                                      geoFacetElemsd=geoFacets, quad=quad, &
                                      facetQuad=facetQuad, &
                                      xij=xij, localFaceNumber=1_I4B)

CALL timeFE%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                     baseContinuity="H1", baseInterpolation="Lagrange", &
                     order=1_I4B, &
                     ipType=TypeInterpolationOpt%Equidistance, &
                     quadratureIsHomogeneous=.TRUE., &
                     quadratureIsOrder=.TRUE., &
                     quadratureOrder=[8_I4B])
CALL timeGeometry%Copy(timeFE)
CALL timeFE%SetOrder(order=3_I4B)
timeCoords(1, :) = times
CALL timeFE%GetQuadraturePoints(quad=timeQuad)
CALL timeFE%GetLocalElemShapeData(elemsd=timeShapes, quad=timeQuad)
CALL timeGeometry%GetLocalElemShapeData(elemsd=geoTimeShapes, &
                                        quad=timeQuad)
CALL timeFE%GetGlobalElemShapeData(elemsd=timeShapes, &
                                   geoelemsd=geoTimeShapes, xij=timeCoords)

! Test 1: u = (1 + t)(x^2 + y^2)
BLOCK
  CALL func%Initiate(NAME="quadratic", &
                     returnType=TypeFEVariableOpt%scalar, &
                     argType=TypeFEVariableOpt%spaceTime, numArgs=4_I4B, &
                     numReturns=1_I4B)
  funcPtr => ExactValue
  CALL func%SetScalarFunctionPointer(func=funcPtr)
  CALL Check("u = (1 + t)(x^2 + y^2)")
  CALL func%DEALLOCATE()
END BLOCK

! Test 2: u = 2
BLOCK
  CALL func%Initiate(NAME="constant", returnType=TypeFEVariableOpt%scalar, &
                     argType=TypeFEVariableOpt%spaceTime, numArgs=4_I4B, &
                     numReturns=1_I4B)
  CALL func%SetScalarConstantVal(val=2.0_DFP)
  CALL Check("u = 2")
  CALL func%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
CALL timeFE%DEALLOCATE()
CALL timeGeometry%DEALLOCATE()

CONTAINS

! project func with onlyFaceBubble false, then compare
! SUM(ans(i, a) N_i T_a) with func at the space-time quadrature points
SUBROUTINE Check(msg)
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the function in the test message

  REAL(DFP) :: args(4), want, got, err
  INTEGER(I4B) :: ips, ipt, nns, nnt

  ans = 0.0_DFP
  CALL obj%GetFacetDOFValue(elemsd=shapes, facetElemsd=facets, &
                            timeElemsd=timeShapes, xij=xij, times=times, &
                            localFaceNumber=1_I4B, func=func, ans=ans, &
                            nrowStart=r1, nrowEnd=r2, ncolStart=c1, &
                            ncolEnd=c2, massMat=massMat, ipiv=ipiv, &
                            funcValue=samples, temp=temp, &
                            onlyFaceBubble=.FALSE.)

  nns = facets%nns
  nnt = timeShapes%nns
  CALL OK(r1 .EQ. 1_I4B .AND. r2 .EQ. nns .AND. c1 .EQ. 1_I4B .AND. &
          c2 .EQ. nnt, msg//": all rows and columns are active")

  err = 0.0_DFP
  args = 0.0_DFP
  DO ipt = 1, timeShapes%nips
    args(4) = timeShapes%coord(1, ipt)
    DO ips = 1, facets%nips
      args(1:2) = facets%coord(1:2, ips)
      CALL func%Get(val=want, args=args)
      got = DOT_PRODUCT(facets%N(1:nns, ips), &
                        MATMUL(ans(1:nns, 1:nnt), timeShapes%N(1:nnt, ipt)))
      err = MAX(err, ABS(got - want))
    END DO
  END DO

  CALL Display(err, msg//": max error = ")
  CALL OK(err .LT. tol, msg//" is reproduced on the space-time facet")
END SUBROUTINE Check

SUBROUTINE ExactValue(args, nargs, val)
  REAL(DFP), INTENT(IN) :: args(:)
  !! x, y, z, t
  INTEGER(I4B), INTENT(IN) :: nargs
  !! number of arguments
  REAL(DFP), INTENT(INOUT) :: val
  !! function value
  val = (1.0_DFP + args(4)) * (args(1)**2 + args(2)**2)
END SUBROUTINE ExactValue

END PROGRAM main
