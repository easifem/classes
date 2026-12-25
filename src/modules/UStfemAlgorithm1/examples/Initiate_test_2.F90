!> author: Shion Shimizu
! date: 2026-12-25
! summary: One time step of a scalar first order equation with the U
!   form, compared with the exact discrete solution
!
! The test solves `M du/dt + K u = F` with M = 3, K = 6 (lambda =
! K/M = 2) and a constant F on one time element [1, 1.5], so
! z = lambda h = 1. It assembles the system of the kernel,
!
! `(massMatCoeff M + stiffMatCoeff K) sol = forceCoeff F_st +
! rhs_m_u1 M u0 + rhs_k_u1 K u0`,
!
! with `F_st = F kt [1, ..., 1]`, solves it and computes
! `u1 = dis . x` and `v1 = vel . x` with `x = [u0, v0, sol]`.
!
! The time discontinuous Galerkin method of order p gives
! `u1 - F/K = R(z) (u0 - F/K)`, where R is the Pade approximant of
! type (p, p + 1) of exp(-z). The discrete rate satisfies
! `M v + K u = F` in the element, so `v1 = (F - K u1) / M`. v0 does not
! change the result. The nodal values satisfy `M vNodal + K uNodal = F`
! and the jump is `uNodal(1) - u0`, since the first time node is tn.
!
! The test checks the orders 1, 2, 3, the scaling options "I", "M",
! "K", and three cases: F = 0; F = 3 with u0 = 1; and the steady state
! u0 = F/K, where u1 = F/K and v1 = 0.

PROGRAM main
USE AbstractStfemAlgorithm1_Class, ONLY: AbstractStfemAlgorithm1_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Lapack_Method, ONLY: GetInvMat
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
USE UStfemAlgorithm1_Class, ONLY: UStfemAlgorithm1_
IMPLICIT NONE

REAL(DFP), PARAMETER :: times(2) = [1.0_DFP, 1.5_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: mval = 3.0_DFP, kval = 6.0_DFP
REAL(DFP), PARAMETER :: v0 = 7.0_DFP
REAL(DFP), PARAMETER :: u0s(3) = [1.0_DFP, 1.0_DFP, 0.5_DFP]
REAL(DFP), PARAMETER :: fs(3) = [0.0_DFP, 3.0_DFP, 3.0_DFP]
CHARACTER(1), PARAMETER :: opts(3) = ["I", "M", "K"]
TYPE(UStfemAlgorithm1_) :: uobj
TYPE(ElemShapeData_) :: elemsd, facetElemsd
INTEGER(I4B) :: order, io, ii
REAL(DFP) :: z, rz, u1, v1, jump, u1ex, v1ex
REAL(DFP), ALLOCATABLE :: unod(:), vnod(:)
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)

z = kval / mval * (times(2) - times(1))

DO order = 1, 3
  CALL GetTimeShapeData(order, elemsd, facetElemsd)
  rz = PadeR(order, z)
  DO io = 1, SIZE(opts)
    CALL uobj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                       scalingOpt=opts(io))
    DO ii = 1, SIZE(u0s)
      label = "order "//CHAR(48 + order)//", "//opts(io)//", case "// &
              CHAR(48 + ii)
      CALL SolveStep(uobj, u0s(ii), fs(ii), u1, v1, jump, unod, vnod)

      u1ex = fs(ii) / kval + rz * (u0s(ii) - fs(ii) / kval)
      v1ex = (fs(ii) - kval * u1ex) / mval
      CALL OK(ABS(u1 - u1ex) .LT. tol, label//": u1 = R(z) u0")
      CALL OK(ABS(v1 - v1ex) .LT. tol, label//": v1 = (F - K u1) / M")
      CALL OK(ALL(ABS(mval * vnod + kval * unod - fs(ii)) .LT. tol), &
              label//": M vNodal + K uNodal = F")
      CALL OK(ABS(jump - (unod(1) - u0s(ii))) .LT. tol, &
              label//": jump = u(tn+) - u0")
    END DO
  END DO
END DO

CALL uobj%DEALLOCATE()

CONTAINS

! Solves one step of M du/dt + K u = F with the coefficients of obj.
! Returns u1, v1, the jump u(tn+) - u0, and the nodal value and rate.
SUBROUTINE SolveStep(obj, u0, f, u1, v1, jump, unod, vnod)
  CLASS(AbstractStfemAlgorithm1_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: u0, f
  REAL(DFP), INTENT(OUT) :: u1, v1, jump
  REAL(DFP), ALLOCATABLE, INTENT(OUT) :: unod(:), vnod(:)

  INTEGER(I4B) :: n
  REAL(DFP), ALLOCATABLE :: amat(:, :), ainv(:, :), rhs(:), fst(:), x(:)

  n = obj%nrow
  ALLOCATE (amat(n, n), ainv(n, n), rhs(n), fst(n), x(n + 2))

  fst = f * SUM(obj%kt, DIM=2)
  amat = obj%massMatCoeff * mval + obj%stiffMatCoeff * kval
  rhs = MATMUL(obj%forceCoeff, fst) + obj%rhs_m_u1 * mval * u0 + &
        obj%rhs_k_u1 * kval * u0
  CALL GetInvMat(A=amat, invA=ainv)

  x(1) = u0
  x(2) = v0
  x(3:n + 2) = MATMUL(ainv, rhs)

  u1 = DOT_PRODUCT(obj%dis, x)
  v1 = DOT_PRODUCT(obj%vel, x)
  jump = DOT_PRODUCT(obj%jumpDis, x)
  unod = obj%stdisp_u0 * u0 + MATMUL(obj%stdisp_sol, x(3:n + 2))
  vnod = obj%stvel_u0 * u0 + MATMUL(obj%stvel_sol, x(3:n + 2))
END SUBROUTINE SolveStep

! Pade approximant of type (p, p + 1) of exp(-z)
FUNCTION PadeR(p, z) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: p
  REAL(DFP), INTENT(IN) :: z
  REAL(DFP) :: ans

  INTEGER(I4B) :: m, n, j
  REAL(DFP) :: num, den

  m = p
  n = p + 1
  num = 0.0_DFP
  DO j = 0, m
    num = num + Fact(m + n - j) * Fact(m) / &
          (Fact(m + n) * Fact(j) * Fact(m - j)) * (-z)**j
  END DO
  den = 0.0_DFP
  DO j = 0, n
    den = den + Fact(m + n - j) * Fact(n) / &
          (Fact(m + n) * Fact(j) * Fact(n - j)) * z**j
  END DO
  ans = num / den
END FUNCTION PadeR

! Factorial of k as a real number
FUNCTION Fact(k) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: k
  REAL(DFP) :: ans

  ans = GAMMA(REAL(k + 1, DFP))
END FUNCTION Fact

! Shape data of a Lagrange time element on times and of its facets
SUBROUTINE GetTimeShapeData(order, elemsd, facetElemsd)
  INTEGER(I4B), INTENT(IN) :: order
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd, facetElemsd

  TYPE(OneDimLagrangeFE_) :: fe
  TYPE(ElemShapeData_) :: geoelemsd
  TYPE(QuadraturePoint_) :: quad

  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=order, quadratureIsOrder=.TRUE., &
                   quadratureOrder=2 * order + 2)
  CALL fe%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                     geoelemsd=geoelemsd, quad=quad)
  CALL fe%GetGlobalTimeFacetElemShapeData(elemsd=facetElemsd, &
                                          times=times, geoelemsd=geoelemsd)
  CALL fe%DEALLOCATE()
END SUBROUTINE GetTimeShapeData

END PROGRAM main
