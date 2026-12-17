!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Initiate of TDGAlgorithm2_ when the quadrature of `elemsd`
!   differs from the quadrature of `fe`
!
! The time element is a Lagrange element on [t1, t2] = [2, 2.4], so
! h = 0.4. Two elements of the same order have different quadrature
! orders. One gives `elemsd`, and the other one is passed as `fe`.
!
! With alpha = 0, bt(j, i) is the integral of T_j from t1 to the i-th
! quadrature point t(i) of `elemsd`. The functions T_j sum to 1, so:
!
!- SUM(bt(:, i)) = t(i) - t1.
!- SUM(kt) = h^2 / 2.
!
! For order 1, T_2 = (t - t1) / h, so bt(2, i) = (t(i) - t1)^2 / (2 h).
!
! For order n, let x = (t - t1) / h. Each power x^m with m = 0, ..., n is
! a sum of c_j T_j. The coefficients are c = ct^(-1) b, where b_j is the
! integral of T_j x^m. The integral of x^m gives
!
!   SUM_j c_j bt(j, i) = h x(i)^(m + 1) / (m + 1).
!
! The n + 1 powers are linearly independent, so this checks every
! bt(j, i), not only the sum.
!
! The test uses orders 1 to 10, with more points in `elemsd` than in
! `fe`, and then fewer. It also checks that the coefficients do not
! depend on the quadrature of `fe`.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Lapack_Method, ONLY: GetInvMat
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE TDGAlgorithm2_Class, ONLY: TDGAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [2.0_DFP, 2.4_DFP]
REAL(DFP), PARAMETER :: h = 0.4_DFP
TYPE(TDGAlgorithm2_) :: obj, same
TYPE(OneDimLagrangeFE_) :: fe, quadFE
TYPE(ElemShapeData_) :: elemsd, facetElemsd
INTEGER(I4B) :: order
CHARACTER(32) :: label

CALL e%SetQuietMode(math%yes)

DO order = 1, 10
  ! Test 1: elemsd has more quadrature points than fe
  WRITE (label, "(A, I0, A)") "order ", order, ", more points"
  CALL Check(order=order, feOrder=2 * order + 2, &
             elemsdOrder=2 * order + 6, label=TRIM(label))

  ! Test 2: elemsd has fewer quadrature points than fe
  WRITE (label, "(A, I0, A)") "order ", order, ", fewer points"
  CALL Check(order=order, feOrder=2 * order + 6, &
             elemsdOrder=2 * order + 2, label=TRIM(label))
END DO

CONTAINS

! Checks the coefficients for the given quadrature orders
SUBROUTINE Check(order, feOrder, elemsdOrder, label)
  INTEGER(I4B), INTENT(IN) :: order, feOrder, elemsdOrder
  CHARACTER(*), INTENT(IN) :: label

  REAL(DFP), ALLOCATABLE :: dt(:)
  INTEGER(I4B) :: n, nips

  CALL SetTimeElement(fe, order, feOrder)
  CALL SetTimeElement(quadFE, order, elemsdOrder)
  CALL GetTimeShapeData(quadFE)

  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                    alpha=0.0_DFP)
  CALL same%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=quadFE, &
                     alpha=0.0_DFP)

  n = obj%nrow
  nips = elemsd%nips
  dt = elemsd%coord(1, 1:nips) - times(1)

  CALL OK(ALL(ABS(SUM(obj%bt(1:n, 1:nips), dim=1) - dt) .LT. tol), &
          label//": SUM(bt) = t - t1")
  CALL OK(ABS(SUM(obj%kt(1:n, 1:n)) - h**2 / 2.0_DFP) .LT. tol, &
          label//": SUM(kt) = h^2/2")
  CALL OK(PowerError(n, nips, order) .LT. tol, &
          label//": integrals of all powers")
  IF (order .EQ. 1) THEN
    CALL OK(ALL(ABS(obj%bt(2, 1:nips) - dt**2 / (2.0_DFP * h)) &
                .LT. tol), label//": bt of the second function")
  END IF
  CALL OK(ALL(ABS(obj%bt(1:n, 1:nips) - same%bt(1:n, 1:nips)) &
              .LT. tol), label//": bt does not depend on fe")
END SUBROUTINE Check

! Largest error of SUM_j c_j bt(j, i) / h = x(i)^(m + 1) / (m + 1) for all
! quadrature points i and all powers m = 0, ..., order
FUNCTION PowerError(n, nips, order) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n, nips, order
  REAL(DFP) :: ans

  REAL(DFP) :: invct(n, n), c(n), x(nips), w(nips), exact(nips)
  INTEGER(I4B) :: m

  x = (elemsd%coord(1, 1:nips) - times(1)) / h
  w = elemsd%ws(1:nips) * elemsd%js(1:nips) * elemsd%thickness(1:nips)
  invct = obj%ct(1:n, 1:n)
  CALL GetInvMat(invct)

  ans = 0.0_DFP
  DO m = 0, order
    c = MATMUL(invct, MATMUL(elemsd%N(1:n, 1:nips), w * x**m))
    exact = x**(m + 1) / REAL(m + 1, DFP)
    ans = MAX(ans, MAXVAL(ABS(MATMUL(c, obj%bt(1:n, 1:nips)) / h &
                              - exact)))
  END DO
END FUNCTION PowerError

! Lagrange time element with the given quadrature order
SUBROUTINE SetTimeElement(obj, order, quadratureOrder)
  TYPE(OneDimLagrangeFE_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: order, quadratureOrder

  CALL obj%DEALLOCATE()
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=order, quadratureIsOrder=math%yes, &
                    quadratureOrder=quadratureOrder)
END SUBROUTINE SetTimeElement

! Shape data and facet shape data of obj on times
SUBROUTINE GetTimeShapeData(obj)
  TYPE(OneDimLagrangeFE_), INTENT(INOUT) :: obj

  TYPE(ElemShapeData_) :: geoelemsd
  TYPE(QuadraturePoint_) :: quad

  CALL obj%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                      geoelemsd=geoelemsd, quad=quad)
  CALL obj%GetGlobalTimeFacetElemShapeData(elemsd=facetElemsd, &
                                           times=times, geoelemsd=geoelemsd)
END SUBROUTINE GetTimeShapeData

END PROGRAM main
