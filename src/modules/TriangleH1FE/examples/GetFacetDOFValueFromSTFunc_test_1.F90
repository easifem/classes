!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetFacetDOFValue (space-time function) of TriangleH1FE_ at a
!   nonzero time
!
! The triangle has vertices (0, 0), (1, 0), (0, 1). Face 1 is the
! edge y = 0. The facet basis is cubic Lagrange. The function is
! u(x, y, z, t) = t + x, evaluated at times = 2. On face 1 it is
! linear in x.
! Test 1: with onlyFaceBubble false, the facet DOFs reproduce u at the
! facet quadrature points.
! Test 2: with onlyFaceBubble true, the routine returns the two interior
! DOFs. The vertex DOFs are u at t = 2, which is 2 at x = 0 and 3 at
! x = 1. Together, the vertex and interior DOFs reproduce u. The
! interior DOFs are not zero, because the vertex functions of the cubic
! Lagrange basis are cubic.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: time = 2.0_DFP
TYPE(TriangleH1LagrangeFE_) :: obj, geometry
TYPE(UserFunction_) :: func
TYPE(ElemShapeData_) :: shapes(3), geoShapes(3), facets(3), geoFacets(3)
TYPE(QuadraturePoint_) :: quad(3), facetQuad(3)
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcPtr
REAL(DFP) :: xij(2, 3), ans(10), massMat(10, 10)
REAL(DFP), ALLOCATABLE :: samples(:)
INTEGER(I4B) :: ipiv(10), tsize, count

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., &
                  quadratureOrder=[4_I4B])

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP]

CALL geometry%Copy(obj)
CALL obj%SetOrder(order=3_I4B)
CALL obj%SetQuadratureOrder(order1=8_I4B)
CALL obj%GetAllFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, tsize=count)
CALL obj%GetAllLocalFacetElemShapeData(elemsd=shapes, facetElemsd=facets, &
                                       quad=quad, facetQuad=facetQuad, &
                                       tsize=count)
CALL geometry%GetAllLocalFacetElemShapeData( &
  elemsd=geoShapes, facetElemsd=geoFacets, &
  quad=quad, facetQuad=facetQuad, tsize=count)
CALL obj%GetAllGlobalFacetElemShapeData(elemsd=shapes, facetElemsd=facets, &
                                        geoElemsd=geoShapes, &
                                        geoFacetElemsd=geoFacets, xij=xij, &
                                        tsize=count)
ALLOCATE (samples(MAXVAL(facets%nips)))

CALL func%Initiate(NAME="t_plus_x", returnType=TypeFEVariableOpt%scalar, &
                   argType=TypeFEVariableOpt%spaceTime, numArgs=4_I4B, &
                   numReturns=1_I4B)
funcPtr => TPlusX
CALL func%SetScalarFunctionPointer(func=funcPtr)

! Test 1: all facet DOFs reproduce u = t + x
BLOCK
  INTEGER(I4B) :: ips, nns
  REAL(DFP) :: err, want, got

  ans = 0.0_DFP
  CALL obj%GetFacetDOFValue(elemsd=shapes(1), facetElemsd=facets(1), &
                            xij=xij, times=time, localFaceNumber=1_I4B, &
                            func=func, ans=ans, tsize=tsize, &
                            massMat=massMat, ipiv=ipiv, &
                            funcValue=samples, onlyFaceBubble=.FALSE.)
  nns = facets(1)%nns
  CALL OK(tsize .EQ. nns, "all DOFs: tsize = facet nns")

  err = 0.0_DFP
  DO ips = 1, facets(1)%nips
    want = time + facets(1)%coord(1, ips)
    got = DOT_PRODUCT(facets(1)%N(1:nns, ips), ans(1:nns))
    err = MAX(err, ABS(got - want))
  END DO
  CALL OK(err .LT. tol, "all DOFs: u = t + x reproduced on face 1")
END BLOCK

! Test 2: the vertex values and the bubble DOFs reproduce u = t + x
BLOCK
  INTEGER(I4B) :: ips
  REAL(DFP) :: err, want, got, dof(4)

  ans = 0.0_DFP
  CALL obj%GetFacetDOFValue(elemsd=shapes(1), facetElemsd=facets(1), &
                            xij=xij, times=time, localFaceNumber=1_I4B, &
                            func=func, ans=ans, tsize=tsize, &
                            massMat=massMat, ipiv=ipiv, &
                            funcValue=samples, onlyFaceBubble=.TRUE.)
  CALL OK(tsize .EQ. 2_I4B, "bubble DOFs: tsize = 2")

  dof(1:2) = [time, time + 1.0_DFP]
  dof(3:4) = ans(1:2)
  err = 0.0_DFP
  DO ips = 1, facets(1)%nips
    want = time + facets(1)%coord(1, ips)
    got = DOT_PRODUCT(facets(1)%N(1:4, ips), dof)
    err = MAX(err, ABS(got - want))
  END DO
  CALL OK(err .LT. tol, "bubble DOFs: u = t + x reproduced with vertices")
END BLOCK

CALL func%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
IF (ALLOCATED(samples)) DEALLOCATE (samples)

CONTAINS

SUBROUTINE TPlusX(args, nargs, val)
  REAL(DFP), INTENT(IN) :: args(:)
  !! x, y, z, t
  INTEGER(I4B), INTENT(IN) :: nargs
  !! number of arguments
  REAL(DFP), INTENT(INOUT) :: val
  !! function value
  val = args(4) + args(1)
END SUBROUTINE TPlusX

END PROGRAM main
