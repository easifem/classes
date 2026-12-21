!> author: Shion Shimizu
! date: 2026-12-19
! summary: GetBt_ of LCVStfemAlgorithm2_
!
! GetBt_ gives bt at reference times xi in [-1, 1]. Initiate stores bt
! at the quadrature points of elemsd and at both ends. So:
!
!- GetBt_ at the quadrature points of elemsd is obj%bt
!- GetBt_ at xi = -1 is bt_left and at xi = 1 is bt_right
!- for alpha = 0, GetBt_ at xi = 1 is the integral of T over the slab,
!  which is the row sum of kt
!
! The time element is a Lagrange element on [2, 2.4]. The test checks
! orders 1, 2 and 3 with alpha = 0, 0.4 and 1.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LCVStfemAlgorithm2_Class, ONLY: LCVStfemAlgorithm2_
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [2.0_DFP, 2.4_DFP]
REAL(DFP), PARAMETER :: alphas(3) = [0.0_DFP, 0.4_DFP, 1.0_DFP]
TYPE(LCVStfemAlgorithm2_) :: obj
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: ans(4, 20)
INTEGER(I4B) :: order, ia, nrow, ncol, nips
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)

DO order = 1, 3
  CALL GetTimeShapeData(order, fe, elemsd, facetElemsd, quad)
  nips = elemsd%nips
  DO ia = 1, SIZE(alphas)
    label = "order "//CHAR(48 + order)//", alpha "// &
            CHAR(48 + NINT(10 * alphas(ia)))//"/10"
    CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                      alpha=alphas(ia))

    ! Test 1: at the quadrature points
    CALL obj%GetBt_(fe=fe, xi=quad%points(1, 1:nips), ans=ans, &
                    nrow=nrow, ncol=ncol)
    CALL OK(nrow .EQ. order + 1 .AND. ncol .EQ. nips, label//": shape")
    CALL OK(ALL(ABS(ans(1:nrow, 1:ncol) - obj%bt) .LT. tol), &
            label//": bt at quadrature points")

    ! Test 2: at both ends
    CALL obj%GetBt_(fe=fe, xi=[-1.0_DFP, 1.0_DFP], ans=ans, nrow=nrow, &
                    ncol=ncol)
    CALL OK(ncol .EQ. 2, label//": ncol = 2")
    CALL OK(ALL(ABS(ans(1:nrow, 1) - obj%bt_left) .LT. tol), &
            label//": bt_left")
    CALL OK(ALL(ABS(ans(1:nrow, 2) - obj%bt_right) .LT. tol), &
            label//": bt_right")
    IF (ia .EQ. 1) THEN
      CALL OK(ALL(ABS(ans(1:nrow, 2) - SUM(obj%kt, dim=2)) .LT. tol), &
              label//": bt at tn+1 = row sums of kt")
    END IF
  END DO
END DO

CALL obj%DEALLOCATE()
CALL fe%DEALLOCATE()

CONTAINS

! Lagrange time element on times, its shape data, facet shape data and
! the quadrature points of elemsd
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
