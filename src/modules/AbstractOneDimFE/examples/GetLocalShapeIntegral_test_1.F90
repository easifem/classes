!> author: Shion Shimizu
! date: 2026-12-21
! summary: Integral of the shape functions on the reference element
!
! GetLocalShapeIntegral_ returns, for each point xi(i) in [-1, 1],
!
! ans(j, i) = INT_{-1}^{xi(i)} N_j(eta) d eta
!
! The tests check:
!
! - Lagrange order 1, against the exact integrals,
! - Lagrange order 2, the integrals sum to 1 + xi,
! - hierarchical order 3: the integral is 0 at -1, it is the integral
!   over the element at 1, and its derivative is the shape function.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE QuadraturePoint_Method, ONLY: QuadPoint_Initiate => Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: xi(5) = [-1.0_DFP, -0.5_DFP, 0.0_DFP, &
                                 0.5_DFP, 1.0_DFP]
REAL(DFP) :: ans(4, 5)
INTEGER(I4B) :: nrow, ncol

CALL e%SetQuietMode(math%yes)

! Test 1: Lagrange order 1, N1 = (1 - xi)/2, N2 = (1 + xi)/2
BLOCK
  TYPE(OneDimLagrangeFE_) :: fe
  REAL(DFP) :: exact(2, 5)

  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   ipType=ipopt%Equidistance, order=1_I4B, &
                   quadratureIsOrder=.TRUE., quadratureOrder=2_I4B)
  CALL fe%GetLocalShapeIntegral_(xi=xi, ans=ans, nrow=nrow, ncol=ncol)

  exact(1, :) = 0.5_DFP * xi - 0.25_DFP * xi**2 + 0.75_DFP
  exact(2, :) = 0.5_DFP * xi + 0.25_DFP * xi**2 + 0.25_DFP

  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 5, "Lagrange 1: nrow, ncol")
  CALL OK(ALL(ABS(ans(1:2, 1:5) - exact) .LT. tol), &
          "Lagrange 1: exact integrals")
  CALL fe%DEALLOCATE()
END BLOCK

! Test 2: Lagrange order 2, the shape functions sum to 1
BLOCK
  TYPE(OneDimLagrangeFE_) :: fe

  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   ipType=ipopt%Equidistance, order=2_I4B, &
                   quadratureIsOrder=.TRUE., quadratureOrder=4_I4B)
  CALL fe%GetLocalShapeIntegral_(xi=xi, ans=ans, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 3, "Lagrange 2: nrow")
  CALL OK(ALL(ABS(SUM(ans(1:3, 1:5), dim=1) - (1.0_DFP + xi)) .LT. tol), &
          "Lagrange 2: sum is 1 + xi")
  CALL fe%DEALLOCATE()
END BLOCK

! Test 3: hierarchical order 3
BLOCK
  TYPE(OneDimHierarchicalFE_) :: fe
  TYPE(QuadraturePoint_) :: quad
  TYPE(ElemShapeData_) :: elemsd
  REAL(DFP), PARAMETER :: h = 1.0E-4_DFP, x0 = 0.3_DFP
  REAL(DFP) :: intN(4), dI(4, 2), points(2, 1)
  INTEGER(I4B) :: nns

  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                   order=3_I4B, quadratureType=ipopt%GaussLegendre, &
                   quadratureOrder=6_I4B)
  CALL fe%GetLocalShapeIntegral_(xi=xi, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4, "Hierarchy 3: nrow")
  CALL OK(ALL(ABS(ans(1:4, 1)) .LT. tol), "Hierarchy 3: zero at -1")

  ! integral over the element with the quadrature of fe
  CALL fe%GetQuadraturePoints(quad)
  CALL fe%GetLocalElemShapeData(elemsd, quad)
  nns = elemsd%nns
  intN(1:nns) = MATMUL(elemsd%N(1:nns, 1:elemsd%nips), &
                       elemsd%ws(1:elemsd%nips))
  CALL OK(ALL(ABS(ans(1:4, 5) - intN(1:4)) .LT. tol), &
          "Hierarchy 3: integral over the element at 1")

  ! central difference of the integral at x0 is N(x0)
  CALL fe%GetLocalShapeIntegral_(xi=[x0 - h, x0 + h], ans=dI, &
                                 nrow=nrow, ncol=ncol)
  points(1, 1) = x0
  points(2, 1) = 1.0_DFP
  CALL QuadPoint_Initiate(obj=quad, points=points)
  CALL fe%GetLocalElemShapeData(elemsd, quad)
  CALL OK(ALL(ABS((dI(1:4, 2) - dI(1:4, 1)) / (2.0_DFP * h) &
                  - elemsd%N(1:4, 1)) .LT. 1.0E-6_DFP), &
          "Hierarchy 3: derivative is N")
  CALL fe%DEALLOCATE()
END BLOCK

END PROGRAM main
