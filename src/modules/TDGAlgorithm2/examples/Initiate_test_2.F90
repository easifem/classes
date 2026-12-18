!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Identities of the TDGAlgorithm2_ coefficients for any order
!   and alpha
!
! The time element is a Lagrange element on [t1, t2] = [2, 2.4], so
! h = 0.4. The shape functions T_i sum to 1. This gives identities that
! hold for every order and every alpha:
!
!- SUM(kt) = h^2 / 2, because SUM_j bt(j, t) = t - t1 when v = 1.
!- The weak kinematic relation keeps constants, so at = 1 at every
!  quadrature point, at_right = 1 and SUM(rhs_k_u1) = -h.
!- The end displacement is exact: dis(i+3) = integral of T_i, which is
!  the row sum of ct. So dis(4:) = SUM(ct, dim=2).
!- SUM(vel(4:)) = 1, SUM(jumpVel(4:)) = 1 and SUM(acc(4:)) = 0.
!- The initial guess of every nodal velocity is v0, so
!  initialGuess = [0, 1, 0, 0, ...] and only its flag 2 is false.
!
! The test checks orders 1, 2 and 3 with alpha = 0, 0.3 and 1.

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
REAL(DFP), PARAMETER :: h = 0.4_DFP
REAL(DFP), PARAMETER :: alphas(3) = [0.0_DFP, 0.3_DFP, 1.0_DFP]
TYPE(TDGAlgorithm2_) :: obj
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd
INTEGER(I4B) :: order, ia
CHARACTER(32) :: label

CALL e%SetQuietMode(math%yes)

DO order = 1, 3
  CALL GetTimeShapeData(order, fe, elemsd, facetElemsd)
  DO ia = 1, SIZE(alphas)
    CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                      alpha=alphas(ia))
    WRITE (label, "(A, I1, A, F3.1)") "order ", order, ", alpha ", &
      alphas(ia)
    CALL CheckIdentities(TRIM(label))
  END DO
END DO

CALL obj%DEALLOCATE()
CALL fe%DEALLOCATE()

CONTAINS

! Checks the identities for the current obj
SUBROUTINE CheckIdentities(label)
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B) :: n

  n = obj%nrow
  CALL OK(ABS(SUM(obj%kt) - h**2 / 2.0_DFP) .LT. tol, &
          label//": SUM(kt) = h^2/2")
  CALL OK(ALL(ABS(obj%at - 1.0_DFP) .LT. tol), label//": at = 1")
  CALL OK(ABS(obj%at_right - 1.0_DFP) .LT. tol, label//": at_right = 1")
  CALL OK(ABS(SUM(obj%rhs_k_u1) + h) .LT. tol, &
          label//": SUM(rhs_k_u1) = -h")
  CALL OK(ALL(ABS(obj%dis(4:n + 3) - SUM(obj%ct, dim=2)) .LT. tol), &
          label//": dis(4:) = row sums of ct")
  CALL OK(ABS(SUM(obj%vel(4:n + 3)) - 1.0_DFP) .LT. tol, &
          label//": SUM(vel(4:)) = 1")
  CALL OK(ABS(SUM(obj%jumpVel(4:n + 3)) - 1.0_DFP) .LT. tol, &
          label//": SUM(jumpVel(4:)) = 1")
  CALL OK(ABS(SUM(obj%acc(4:n + 3))) .LT. tol / h, &
          label//": SUM(acc(4:)) = 0")
  CALL OK(ABS(obj%initialGuess(2) - 1.0_DFP) .LT. tol, &
          label//": initialGuess(2) = 1")
  CALL OK(ABS(obj%initialGuess(1)) + ABS(obj%initialGuess(3)) &
          + SUM(ABS(obj%initialGuess(4:n + 3))) .LT. tol, &
          label//": other entries of initialGuess are 0")
  CALL OK(.NOT. obj%initialGuess_zero(2) .AND. &
          obj%initialGuess_zero(1) .AND. obj%initialGuess_zero(3), &
          label//": zero flags of initialGuess")
END SUBROUTINE CheckIdentities

! Lagrange time element on times, its shape data and facet shape data
SUBROUTINE GetTimeShapeData(order, fe, elemsd, facetElemsd)
  INTEGER(I4B), INTENT(IN) :: order
  TYPE(OneDimLagrangeFE_), INTENT(INOUT) :: fe
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd, facetElemsd

  TYPE(ElemShapeData_) :: geoelemsd
  TYPE(QuadraturePoint_) :: quad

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
