!> author: Shion Shimizu
! date: 2026-12-19
! summary: Displacement, velocity and test functions at the time
!   quadrature points
!
! Initiate of each child fills disQP, velQP and testQP. Column q of
! disQP gives u(t_q) as coefficients of [u0, v0, a0, sol]; velQP gives
! v(t_q). testQP(:, q) = forceCoeff T(t_q) w_q.
!
! A kernel for a nonlinear material replaces K u by the sum over q of
! testQP(:, q) f(u(t_q)). For a linear material this must give the
! integrated coefficients again, for every child and scaling option:
!
!- SUM_q testQP(:, q) disQP(4:, q)^T = stiffMatCoeff
!- SUM_q testQP(:, q) disQP(1, q) = -rhs_k_u1
!- SUM_q testQP(:, q) velQP(4:, q)^T = dampMatCoeff
!- SUM_q testQP(:, q) velQP(1, q) = -rhs_c_u1
!
! The test also checks the values: disQP(4:, q) = T(t_q) for UStfem;
! velQP(4:, q) = T(t_q) for VStfem and LCVStfem; disQP(4:, :) = bt for
! LCVStfem. It checks UStfem, VStfem and LCVStfem (alpha = 0, 0.5, 1)
! with orders 1, 2, 3 and the scaling options "I", "M", "K".

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LCVStfemAlgorithm2_Class, ONLY: LCVStfemAlgorithm2_
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
USE UStfemAlgorithm2_Class, ONLY: UStfemAlgorithm2_
USE VStfemAlgorithm2_Class, ONLY: VStfemAlgorithm2_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: times(2) = [2.0_DFP, 2.4_DFP]
CHARACTER(1), PARAMETER :: opts(3) = ["I", "M", "K"]
CHARACTER(5), PARAMETER :: names(5) = ["U    ", "V    ", "LCV0 ", &
                                       "LCV05", "LCV1 "]
REAL(DFP), PARAMETER :: alphas(5) = [1.0_DFP, 1.0_DFP, 0.0_DFP, &
                                     0.5_DFP, 1.0_DFP]
CLASS(AbstractStfemAlgorithm2_), ALLOCATABLE :: obj
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd
INTEGER(I4B) :: order, io, ic
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)

DO order = 1, 3
  CALL GetTimeShapeData(order, fe, elemsd, facetElemsd)
  DO ic = 1, SIZE(names)
    IF (ALLOCATED(obj)) DEALLOCATE (obj)
    SELECT CASE (ic)
    CASE (1)
      ALLOCATE (UStfemAlgorithm2_ :: obj)
    CASE (2)
      ALLOCATE (VStfemAlgorithm2_ :: obj)
    CASE DEFAULT
      ALLOCATE (LCVStfemAlgorithm2_ :: obj)
    END SELECT

    DO io = 1, SIZE(opts)
      label = TRIM(names(ic))//", order "//CHAR(48 + order)//", "// &
              opts(io)
      CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                        scalingOpt=opts(io), fe=fe, alpha=alphas(ic))
      CALL CheckQP(label)
    END DO
  END DO
END DO

CALL obj%DEALLOCATE()
CALL OK(obj%nips .EQ. 0, "Deallocate: nips = 0")
CALL OK(.NOT. (ALLOCATED(obj%disQP) .OR. ALLOCATED(obj%velQP) .OR. &
               ALLOCATED(obj%testQP)), "Deallocate: QP arrays freed")
CALL fe%DEALLOCATE()

CONTAINS

! Checks disQP, velQP and testQP of obj
SUBROUTINE CheckQP(label)
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B) :: n, nips, q
  REAL(DFP), ALLOCATABLE :: amat(:, :), test(:, :)
  REAL(DFP) :: w

  n = obj%nrow
  nips = elemsd%nips
  CALL OK(obj%nips .EQ. nips, label//": nips")
  CALL OK(ALL(SHAPE(obj%disQP) .EQ. [n + 3, nips]) .AND. &
          ALL(SHAPE(obj%velQP) .EQ. [n + 3, nips]) .AND. &
          ALL(SHAPE(obj%testQP) .EQ. [n, nips]), label//": shapes")

  ALLOCATE (test(n, nips))
  DO q = 1, nips
    w = elemsd%ws(q) * elemsd%js(q) * elemsd%thickness(q)
    test(:, q) = MATMUL(obj%forceCoeff, elemsd%N(1:n, q)) * w
  END DO
  CALL OK(Near2(obj%testQP, test), label//": testQP")

  amat = MATMUL(obj%testQP, TRANSPOSE(obj%disQP(4:n + 3, :)))
  CALL OK(Near2(amat, obj%stiffMatCoeff), label//": stiffMatCoeff")
  CALL OK(Near1(MATMUL(obj%testQP, obj%disQP(1, :)), -obj%rhs_k_u1), &
          label//": rhs_k_u1")
  CALL OK(Near1(MATMUL(obj%testQP, obj%disQP(2, :)), -obj%rhs_k_v1), &
          label//": rhs_k_v1")
  amat = MATMUL(obj%testQP, TRANSPOSE(obj%velQP(4:n + 3, :)))
  CALL OK(Near2(amat, obj%dampMatCoeff), label//": dampMatCoeff")
  CALL OK(Near1(MATMUL(obj%testQP, obj%velQP(1, :)), -obj%rhs_c_u1), &
          label//": rhs_c_u1")
  CALL OK(Near1(MATMUL(obj%testQP, obj%velQP(2, :)), -obj%rhs_c_v1), &
          label//": rhs_c_v1")
  CALL OK(ALL(ABS(obj%disQP(3, :)) .LT. tol) .AND. &
          ALL(ABS(obj%velQP(3, :)) .LT. tol), label//": no a0 term")

  SELECT TYPE (obj)
  TYPE IS (UStfemAlgorithm2_)
    CALL OK(Near2(obj%disQP(4:n + 3, :), elemsd%N(1:n, 1:nips)), &
            label//": disQP(4:, q) = T(t_q)")
  TYPE IS (VStfemAlgorithm2_)
    CALL OK(Near2(obj%velQP(4:n + 3, :), elemsd%N(1:n, 1:nips)), &
            label//": velQP(4:, q) = T(t_q)")
  TYPE IS (LCVStfemAlgorithm2_)
    CALL OK(Near2(obj%velQP(4:n + 3, :), elemsd%N(1:n, 1:nips)), &
            label//": velQP(4:, q) = T(t_q)")
    CALL OK(Near2(obj%disQP(4:n + 3, :), obj%bt), &
            label//": disQP(4:, :) = bt")
    CALL OK(Near1(obj%disQP(1, :), obj%at), label//": disQP(1, :) = at")
  END SELECT
END SUBROUTINE CheckQP

! True if a and b agree within tol relative to the largest entry of b
FUNCTION Near1(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = ALL(ABS(a - b) .LE. tol * MAX(1.0_DFP, MAXVAL(ABS(b))))
END FUNCTION Near1

! True if a and b agree within tol relative to the largest entry of b
FUNCTION Near2(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:, :), b(:, :)
  LOGICAL(LGT) :: ans

  ans = ALL(SHAPE(a) .EQ. SHAPE(b))
  IF (ans) ans = ALL(ABS(a - b) .LE. tol * MAX(1.0_DFP, MAXVAL(ABS(b))))
END FUNCTION Near2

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
