!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: GetFacetDOFValue (space-time function) of QuadrangleH1FE_ for
!   a vector function with 12 components
!
! The quadrangle is the unit square. Face 1 is the edge y = 0. The facet
! basis is cubic Lagrange. Component k of the function is
! u_k(x, y, z, t) = k (t + x + z), evaluated at times = 2.
! The element is two-dimensional, so z = 0 and u_k = k (2 + x).
! Tests 1 and 2: with onlyFaceBubble false, the facet DOFs reproduce u_k
! at the facet quadrature points.
! Test 3: with onlyFaceBubble true, the routine returns the two interior
! DOFs. The vertex DOFs are 2 k at x = 0 and 3 k at x = 1. Together, the
! vertex and interior DOFs reproduce u_k.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: InterfaceVectorSubroutine
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadrangleH1LagrangeFE_Class, ONLY: QuadrangleH1LagrangeFE_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tcompo = 12
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: time = 2.0_DFP
TYPE(QuadrangleH1LagrangeFE_) :: obj, geometry
TYPE(UserFunction_) :: func
TYPE(ElemShapeData_) :: shapes, geoShapes, facets, geoFacets
TYPE(QuadraturePoint_) :: quad, facetQuad
PROCEDURE(InterfaceVectorSubroutine), POINTER :: funcPtr
REAL(DFP) :: xij(2, 4), ans(10), massMat(10, 10), samples(100)
INTEGER(I4B) :: ipiv(10), tsize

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

CALL func%Initiate(NAME="vector", returnType=TypeFEVariableOpt%vector, &
                   argType=TypeFEVariableOpt%spaceTime, numArgs=4_I4B, &
                   numReturns=tcompo)
funcPtr => VectorValue
CALL func%SetVectorFunctionPointer(func=funcPtr)

! Test 1: the last component
BLOCK
  ans = 0.0_DFP
  CALL obj%GetFacetDOFValue(elemsd=shapes, facetElemsd=facets, &
                            xij=xij, times=time, localFaceNumber=1_I4B, &
                            func=func, ans=ans, tsize=tsize, &
                            massMat=massMat, ipiv=ipiv, &
                            funcValue=samples, onlyFaceBubble=.FALSE., &
                            icompo=tcompo)
  CALL OK(tsize .EQ. 4_I4B, "icompo=12: tsize = 4")
  CALL OK(MaxError(12.0_DFP) .LT. tol, "icompo=12: u_12 is reproduced")
END BLOCK

! Test 2: the default component is the first one
BLOCK
  ans = 0.0_DFP
  CALL obj%GetFacetDOFValue(elemsd=shapes, facetElemsd=facets, &
                            xij=xij, times=time, localFaceNumber=1_I4B, &
                            func=func, ans=ans, tsize=tsize, &
                            massMat=massMat, ipiv=ipiv, &
                            funcValue=samples, onlyFaceBubble=.FALSE.)
  CALL OK(MaxError(1.0_DFP) .LT. tol, "no icompo: u_1 is reproduced")
END BLOCK

! Test 3: the vertex values and the bubble DOFs reproduce u_12
BLOCK
  REAL(DFP) :: bubble(2)

  ans = 0.0_DFP
  CALL obj%GetFacetDOFValue(elemsd=shapes, facetElemsd=facets, &
                            xij=xij, times=time, localFaceNumber=1_I4B, &
                            func=func, ans=ans, tsize=tsize, &
                            massMat=massMat, ipiv=ipiv, &
                            funcValue=samples, onlyFaceBubble=.TRUE., &
                            icompo=tcompo)
  CALL OK(tsize .EQ. 2_I4B, "icompo=12: bubble tsize = 2")

  bubble = ans(1:2)
  ans(1:2) = 12.0_DFP * [time, time + 1.0_DFP]
  ans(3:4) = bubble
  CALL OK(MaxError(12.0_DFP) .LT. tol, &
          "icompo=12: bubble DOFs and vertex values reproduce u_12")
END BLOCK

CALL func%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()

CONTAINS

! largest difference between SUM(ans(i) N_i) and coeff * (time + x) at
! the facet quadrature points
FUNCTION MaxError(coeff) RESULT(err)
  REAL(DFP), INTENT(IN) :: coeff
  !! component number
  REAL(DFP) :: err
  !! largest error

  REAL(DFP) :: want, got
  INTEGER(I4B) :: ips, nns

  nns = facets%nns
  err = 0.0_DFP
  DO ips = 1, facets%nips
    want = coeff * (time + facets%coord(1, ips))
    got = DOT_PRODUCT(facets%N(1:nns, ips), ans(1:nns))
    err = MAX(err, ABS(got - want))
  END DO
END FUNCTION MaxError

SUBROUTINE VectorValue(args, nargs, ans, tsize)
  REAL(DFP), INTENT(IN) :: args(:)
  !! x, y, z, t
  INTEGER(I4B), INTENT(IN) :: nargs
  !! number of arguments
  REAL(DFP), INTENT(INOUT) :: ans(:)
  !! function values
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of function values

  INTEGER(I4B) :: ii

  tsize = tcompo
  DO ii = 1, tsize
    ans(ii) = REAL(ii, KIND=DFP) * (args(4) + args(1) + args(3))
  END DO
END SUBROUTINE VectorValue

END PROGRAM main
