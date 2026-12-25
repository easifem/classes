!> author: Shion Shimizu
! date: 2026-12-25
! summary: Values at the time quadrature points and nodal coefficients
!   of the children
!
! Initiate of each child fills disQP, velQP and testQP. Column q of
! disQP gives u(t_q) as coefficients of [u0, v0, sol]; velQP gives
! v(t_q). testQP(:, q) = forceCoeff T(t_q) w_q.
!
! A kernel for a nonlinear material replaces K u by the sum over q of
! testQP(:, q) f(u(t_q)). For a linear material this must give the
! integrated coefficients again, for every child and scaling option:
!
!- SUM_q testQP(:, q) disQP(3:, q)^T = stiffMatCoeff
!- SUM_q testQP(:, q) disQP(1, q) = -rhs_k_u1
!
! In the same way, M v gives massMatCoeff and rhs_m_u1:
!
!- SUM_q testQP(:, q) velQP(3:, q)^T = massMatCoeff
!- SUM_q testQP(:, q) velQP(1, q) = -rhs_m_u1
!
! The nodal coefficients stdisp_* and stvel_* are the L2 projection of
! u(t_q) and v(t_q), and their values at tn+1 are dis and vel. The
! test checks UStfem and VStfem with orders 1, 2, 3 and the scaling
! options "I", "M", "K".

PROGRAM main
USE AbstractStfemAlgorithm1_Class, ONLY: AbstractStfemAlgorithm1_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
USE UStfemAlgorithm1_Class, ONLY: UStfemAlgorithm1_
USE VStfemAlgorithm1_Class, ONLY: VStfemAlgorithm1_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: times(2) = [2.0_DFP, 2.4_DFP]
CHARACTER(1), PARAMETER :: opts(3) = ["I", "M", "K"]
CHARACTER(1), PARAMETER :: names(2) = ["U", "V"]
CLASS(AbstractStfemAlgorithm1_), ALLOCATABLE :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd
INTEGER(I4B) :: order, io, ic
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)

DO order = 1, 3
  CALL GetTimeShapeData(order, elemsd, facetElemsd)
  DO ic = 1, SIZE(names)
    IF (ALLOCATED(obj)) DEALLOCATE (obj)
    SELECT CASE (ic)
    CASE (1)
      ALLOCATE (UStfemAlgorithm1_ :: obj)
    CASE DEFAULT
      ALLOCATE (VStfemAlgorithm1_ :: obj)
    END SELECT

    DO io = 1, SIZE(opts)
      label = names(ic)//", order "//CHAR(48 + order)//", "//opts(io)
      CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                        scalingOpt=opts(io))
      CALL CheckQP(label)
      CALL CheckNodal(label)
    END DO
  END DO
END DO

CALL obj%DEALLOCATE()
CALL OK(obj%nips .EQ. 0, "Deallocate: nips = 0")
CALL OK(.NOT. (ALLOCATED(obj%disQP) .OR. ALLOCATED(obj%velQP) .OR. &
               ALLOCATED(obj%testQP)), "Deallocate: QP arrays freed")

CONTAINS

! Checks disQP, velQP and testQP of obj
SUBROUTINE CheckQP(label)
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B) :: n, q
  REAL(DFP), ALLOCATABLE :: test(:, :)
  REAL(DFP) :: w

  n = obj%nrow
  CALL OK(obj%nips .EQ. elemsd%nips, label//": nips")

  ! testQP = forceCoeff T(t_q) w_q
  ALLOCATE (test(n, obj%nips))
  DO q = 1, obj%nips
    w = elemsd%ws(q) * elemsd%js(q) * elemsd%thickness(q)
    test(:, q) = MATMUL(obj%forceCoeff, elemsd%N(1:n, q)) * w
  END DO
  CALL OK(Near2(obj%testQP, test), label//": testQP")

  ! linear material: the sums give the integrated coefficients
  CALL OK(Near2(MATMUL(obj%testQP, TRANSPOSE(obj%disQP(3:n + 2, :))), &
                obj%stiffMatCoeff), label//": stiffMatCoeff from QP")
  CALL OK(Near1(MATMUL(obj%testQP, obj%disQP(1, :)), -obj%rhs_k_u1), &
          label//": rhs_k_u1 from QP")
  CALL OK(Near2(MATMUL(obj%testQP, TRANSPOSE(obj%velQP(3:n + 2, :))), &
                obj%massMatCoeff), label//": massMatCoeff from QP")
  CALL OK(Near1(MATMUL(obj%testQP, obj%velQP(1, :)), -obj%rhs_m_u1), &
          label//": rhs_m_u1 from QP")

  ! v0 is not used inside the element
  CALL OK(ALL(ABS(obj%disQP(2, :)) .LT. tol) .AND. &
          ALL(ABS(obj%velQP(2, :)) .LT. tol), label//": no v0 in QP")
END SUBROUTINE CheckQP

! Checks stvel_* and stdisp_* of obj
SUBROUTINE CheckNodal(label)
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B) :: n, q
  REAL(DFP), ALLOCATABLE :: wt(:, :), te(:)

  n = obj%nrow
  te = facetElemsd%N(1:n, 2)
  ALLOCATE (wt(n, obj%nips))
  DO q = 1, obj%nips
    wt(:, q) = elemsd%N(1:n, q) * elemsd%ws(q) * elemsd%js(q) * &
               elemsd%thickness(q)
  END DO

  ! L2 projection of disQP and velQP
  CALL OK(Near2(obj%stdisp_sol, MATMUL(obj%kt_inv, MATMUL(wt, &
          TRANSPOSE(obj%disQP(3:n + 2, :))))), label//": stdisp_sol")
  CALL OK(Near1(obj%stdisp_u0, MATMUL(obj%kt_inv, &
          MATMUL(wt, obj%disQP(1, :)))), label//": stdisp_u0")
  CALL OK(Near2(obj%stvel_sol, MATMUL(obj%kt_inv, MATMUL(wt, &
          TRANSPOSE(obj%velQP(3:n + 2, :))))), label//": stvel_sol")
  CALL OK(Near1(obj%stvel_u0, MATMUL(obj%kt_inv, &
          MATMUL(wt, obj%velQP(1, :)))), label//": stvel_u0")

  ! the values at tn+1 are the update coefficients
  CALL OK(Near1(MATMUL(te, obj%stdisp_sol), obj%dis(3:n + 2)) .AND. &
          ABS(DOT_PRODUCT(te, obj%stdisp_u0) - obj%dis(1)) .LT. tol, &
          label//": T(tn+1) . uNodal = dis")
  CALL OK(Near1(MATMUL(te, obj%stvel_sol), obj%vel(3:n + 2)) .AND. &
          ABS(DOT_PRODUCT(te, obj%stvel_u0) - obj%vel(1)) .LT. tol, &
          label//": T(tn+1) . vNodal = vel")
END SUBROUTINE CheckNodal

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
