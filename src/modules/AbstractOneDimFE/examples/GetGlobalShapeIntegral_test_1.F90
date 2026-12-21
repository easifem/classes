!> author: Shion Shimizu
! date: 2026-12-21
! summary: Integral of the shape functions on the physical element
!
! GetGlobalShapeIntegral_ returns, for each point x(i) of the element
! with the vertices xij(1, 1) and xij(1, 2),
!
! ans(j, i) = INT_{xij(1, 1)}^{x(i)} N_j(s) ds
!
! The same call serves a time element: x are times and xij holds the
! start and end time.
!
! The tests check:
!
! - Lagrange order 1 on [2, 5], against the exact integrals,
! - hierarchical order 2 on the time element [0.5, 0.9]: it is
!   (dt / 2) times GetLocalShapeIntegral_ at the mapped points,
! - isMapped = .TRUE. with the mapped points gives the same integrals.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B) :: nrow, ncol

CALL e%SetQuietMode(math%yes)

! Test 1: Lagrange order 1 on [2, 5], N1 = (5 - s)/3, N2 = (s - 2)/3
BLOCK
  TYPE(OneDimLagrangeFE_) :: fe
  REAL(DFP), PARAMETER :: x(3) = [2.0_DFP, 3.0_DFP, 5.0_DFP]
  REAL(DFP) :: xij(1, 2), ans(2, 3), exact(2, 3)

  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   ipType=ipopt%Equidistance, order=1_I4B, &
                   quadratureIsOrder=.TRUE., quadratureOrder=2_I4B)
  xij(1, :) = [2.0_DFP, 5.0_DFP]
  CALL fe%GetGlobalShapeIntegral_(x=x, xij=xij, ans=ans, nrow=nrow, &
                                  ncol=ncol)

  exact(1, :) = (5.0_DFP * x - 0.5_DFP * x**2 - 8.0_DFP) / 3.0_DFP
  exact(2, :) = (0.5_DFP * x**2 - 2.0_DFP * x + 2.0_DFP) / 3.0_DFP

  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3, "Lagrange 1: nrow, ncol")
  CALL OK(ALL(ABS(ans - exact) .LT. tol), "Lagrange 1: exact integrals")
  CALL fe%DEALLOCATE()
END BLOCK

! Test 2: time element [0.5, 0.9], hierarchical order 2
BLOCK
  TYPE(OneDimHierarchicalFE_) :: fe
  REAL(DFP), PARAMETER :: tn = 0.5_DFP, tn1 = 0.9_DFP
  REAL(DFP), PARAMETER :: t(4) = [0.5_DFP, 0.6_DFP, 0.75_DFP, 0.9_DFP]
  REAL(DFP) :: times(1, 2), ans(3, 4), ref(3, 4), mapped(3, 4), xi(4)

  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                   order=2_I4B, quadratureType=ipopt%GaussLegendre, &
                   quadratureOrder=4_I4B)
  times(1, :) = [tn, tn1]
  CALL fe%GetGlobalShapeIntegral_(x=t, xij=times, ans=ans, nrow=nrow, &
                                  ncol=ncol)

  xi = 2.0_DFP * (t - tn) / (tn1 - tn) - 1.0_DFP
  CALL fe%GetLocalShapeIntegral_(xi=xi, ans=ref, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 4, "time element: nrow, ncol")
  CALL OK(ALL(ABS(ans - 0.5_DFP * (tn1 - tn) * ref) .LT. tol), &
          "time element: (dt / 2) times the local integral")
  CALL OK(ALL(ABS(ans(:, 1)) .LT. tol), "time element: zero at tn")

  CALL fe%GetGlobalShapeIntegral_(x=xi, xij=times, ans=mapped, &
                                  nrow=nrow, ncol=ncol, isMapped=.TRUE.)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 4, "isMapped: nrow, ncol")
  CALL OK(ALL(ABS(mapped - ans) .LT. tol), &
          "isMapped: same integrals as the physical points")
  CALL fe%DEALLOCATE()
END BLOCK

END PROGRAM main
