!> author: Shion Shimizu
! date: 2026-12-18
! summary: GetBt_ of TDGAlgorithm2_ at given times
!
! The time element is a Lagrange element on [t1, t2] = [2, 2.4], so
! dt = 0.4. For orders 1, 2 and 3 and alpha = 0, 0.3 and 1, the test
! checks GetBt_ at three kinds of times:
!
!- the quadrature points of elemsd: GetBt_ equals obj%bt;
!- xi = 1 (t2): GetBt_ equals bt_right, the integral of T over the slab;
!- xi = -1 (t1): the integral part is zero, so GetBt_ = alpha bt_left.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE TDGAlgorithm2_Class, ONLY: TDGAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [2.0_DFP, 2.4_DFP]
REAL(DFP), PARAMETER :: dt = 0.4_DFP
REAL(DFP), PARAMETER :: alphas(3) = [0.0_DFP, 0.3_DFP, 1.0_DFP]
TYPE(TDGAlgorithm2_) :: obj
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: order, ia
CHARACTER(32) :: label

CALL e%SetQuietMode(math%yes)

DO order = 1, 3
  CALL GetTimeShapeData(order, fe, elemsd, facetElemsd, quad)
  DO ia = 1, SIZE(alphas)
    CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                      alpha=alphas(ia))
    WRITE (label, "(A, I1, A, F3.1)") "order ", order, ", alpha ", &
      alphas(ia)
    CALL Check(TRIM(label))
  END DO
END DO

CALL obj%DEALLOCATE()
CALL fe%DEALLOCATE()

CONTAINS

! Checks GetBt_ for the current obj
SUBROUTINE Check(label)
  CHARACTER(*), INTENT(IN) :: label

  REAL(DFP), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: nrow, ncol, nips

  nips = SIZE(quad%points, 2)
  ALLOCATE (ans(obj%nrow + 1, nips + 1))
  ans = -99.0_DFP

  CALL obj%GetBt_(fe=fe, xi=quad%points(1, :), dt=dt, ans=ans, &
                  nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. obj%nrow, label//": nrow")
  CALL OK(ncol .EQ. nips, label//": ncol")
  CALL OK(ALL(ABS(ans(1:nrow, 1:ncol) - obj%bt(1:nrow, 1:nips)) .LT. tol), &
          label//": bt at the quadrature points")
  CALL OK(ALL(ans(nrow + 1, :) .EQ. -99.0_DFP) .AND. &
          ALL(ans(:, ncol + 1) .EQ. -99.0_DFP), &
          label//": the rest of ans is not changed")

  CALL obj%GetBt_(fe=fe, xi=[1.0_DFP, -1.0_DFP], dt=dt, ans=ans, &
                  nrow=nrow, ncol=ncol)
  CALL OK(ncol .EQ. 2, label//": ncol at the end points")
  CALL OK(ALL(ABS(ans(1:nrow, 1) - obj%bt_right(1:nrow)) .LT. tol), &
          label//": bt at t2 = bt_right")
  CALL OK(ALL(ABS(ans(1:nrow, 1) - SUM(obj%ct, dim=2)) .LT. tol), &
          label//": bt at t2 = row sums of ct")
  CALL OK(ALL(ABS(ans(1:nrow, 2) - obj%alpha * obj%bt_left(1:nrow)) &
              .LT. tol), label//": bt at t1 = alpha bt_left")
END SUBROUTINE Check

! Lagrange time element on times, its shape data and facet shape data
SUBROUTINE GetTimeShapeData(order, fe, elemsd, facetElemsd, quad)
  INTEGER(I4B), INTENT(IN) :: order
  TYPE(OneDimLagrangeFE_), INTENT(INOUT) :: fe
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd, facetElemsd
  TYPE(QuadraturePoint_), INTENT(INOUT) :: quad

  TYPE(ElemShapeData_) :: geoelemsd

  CALL fe%DEALLOCATE()
  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=order, quadratureIsOrder=.TRUE., &
                   quadratureOrder=2 * order + 2)
  CALL fe%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                     geoelemsd=geoelemsd, quad=quad)
  CALL fe%GetGlobalTimeFacetElemShapeData(elemsd=facetElemsd, &
                                          times=times, geoelemsd=geoelemsd)
END SUBROUTINE GetTimeShapeData

END PROGRAM main
