!> author: Shion Shimizu
! date: 2026-12-19
! summary: Nodal velocity and displacement coefficients of the children
!
! Initiate of each child fills stvel_u0, stvel_sol, stdisp_u0 and
! stdisp_sol. The coefficients of the velocity and displacement in the
! time basis are
!
!- vNodal = stvel_u0 u0 + stvel_sol sol
!- uNodal = stdisp_u0 u0 + stdisp_sol sol
!
! The expected values are:
!
!- UStfem: stdisp_sol = I, stdisp_u0 = 0, stvel_sol = kt_inv mt,
!  stvel_u0 = -kt_inv Tn
!- VStfem: stdisp_sol = mt_inv kt, stdisp_u0 = mt_inv Tn, stvel_sol = I,
!  stvel_u0 = 0
!- LCVStfem: stdisp_sol = kt_inv st, stdisp_u0 = kt_inv tat, stvel_sol
!  = I, stvel_u0 = 0
!
! In all cases they are the L2 projection of u(t_q) and v(t_q):
! stdisp_sol = kt_inv SUM_q w_q T_q disQP(4:, q)^T, and the same for
! the other three. They do not depend on scalingOpt. When u is in the
! span of T (UStfem, VStfem, LCVStfem with alpha = 1), T(tn+1) . uNodal
! is the displacement update dis; T(tn+1) . vNodal is vel for all.
!
! The test checks UStfem, VStfem and LCVStfem (alpha = 0, 0.5, 1) with
! orders 1, 2, 3 and the scaling options "I", "M", "K".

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
      CALL CheckNodal(label, ABS(alphas(ic) - 1.0_DFP) .LT. tol)
    END DO
  END DO
END DO

CALL obj%DEALLOCATE()
CALL fe%DEALLOCATE()

CONTAINS

! Checks stvel_* and stdisp_* of obj; uInSpan is true if u is in the
! span of the time shape functions
SUBROUTINE CheckNodal(label, uInSpan)
  CHARACTER(*), INTENT(IN) :: label
  LOGICAL(LGT), INTENT(IN) :: uInSpan

  INTEGER(I4B) :: n, q
  REAL(DFP), ALLOCATABLE :: wt(:, :), tn(:), tn1(:), eye(:, :)

  n = obj%nrow
  tn = facetElemsd%N(1:n, 1)
  tn1 = facetElemsd%N(1:n, 2)
  ALLOCATE (wt(n, obj%nips), eye(n, n))
  DO q = 1, obj%nips
    wt(:, q) = elemsd%N(1:n, q) * elemsd%ws(q) * elemsd%js(q) * &
               elemsd%thickness(q)
  END DO
  eye = 0.0_DFP
  DO q = 1, n
    eye(q, q) = 1.0_DFP
  END DO

  ! L2 projection of disQP and velQP
  CALL OK(Near2(obj%stdisp_sol, MATMUL(obj%kt_inv, MATMUL(wt, &
          TRANSPOSE(obj%disQP(4:n + 3, :))))), label//": stdisp_sol")
  CALL OK(Near1(obj%stdisp_u0, MATMUL(obj%kt_inv, &
          MATMUL(wt, obj%disQP(1, :)))), label//": stdisp_u0")
  CALL OK(Near2(obj%stvel_sol, MATMUL(obj%kt_inv, MATMUL(wt, &
          TRANSPOSE(obj%velQP(4:n + 3, :))))), label//": stvel_sol")
  CALL OK(Near1(obj%stvel_u0, MATMUL(obj%kt_inv, &
          MATMUL(wt, obj%velQP(1, :)))), label//": stvel_u0")

  ! closed forms
  SELECT TYPE (obj)
  TYPE IS (UStfemAlgorithm2_)
    CALL OK(Near2(obj%stdisp_sol, eye) .AND. &
            ALL(ABS(obj%stdisp_u0) .LT. tol), label//": U: stdisp")
    CALL OK(Near2(obj%stvel_sol, MATMUL(obj%kt_inv, obj%mt)) .AND. &
            Near1(obj%stvel_u0, -MATMUL(obj%kt_inv, tn)), &
            label//": U: stvel")
  TYPE IS (VStfemAlgorithm2_)
    CALL OK(Near2(obj%stdisp_sol, MATMUL(obj%mt_inv, obj%kt)) .AND. &
            Near1(obj%stdisp_u0, MATMUL(obj%mt_inv, tn)), &
            label//": V: stdisp")
    CALL OK(Near2(obj%stvel_sol, eye) .AND. &
            ALL(ABS(obj%stvel_u0) .LT. tol), label//": V: stvel")
  TYPE IS (LCVStfemAlgorithm2_)
    CALL OK(Near2(obj%stdisp_sol, MATMUL(obj%kt_inv, obj%st)) .AND. &
            Near1(obj%stdisp_u0, MATMUL(obj%kt_inv, obj%tat)), &
            label//": LCV: stdisp")
    CALL OK(Near2(obj%stvel_sol, eye) .AND. &
            ALL(ABS(obj%stvel_u0) .LT. tol), label//": LCV: stvel")
  END SELECT

  ! the value at tn+1 is the update coefficient
  CALL OK(Near1(MATMUL(tn1, obj%stvel_sol), obj%vel(4:n + 3)) .AND. &
          ABS(DOT_PRODUCT(tn1, obj%stvel_u0) - obj%vel(1)) .LT. tol, &
          label//": T(tn+1) . vNodal = vel")
  IF (uInSpan) THEN
    CALL OK(Near1(MATMUL(tn1, obj%stdisp_sol), obj%dis(4:n + 3)) .AND. &
            ABS(DOT_PRODUCT(tn1, obj%stdisp_u0) - obj%dis(1)) .LT. &
            tol, label//": T(tn+1) . uNodal = dis")
  END IF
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
