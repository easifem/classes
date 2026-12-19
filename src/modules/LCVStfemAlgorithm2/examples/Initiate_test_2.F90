!> author: Shion Shimizu
! date: 2026-12-19
! summary: Initiate of LCVStfemAlgorithm2_ against TDGAlgorithm2_
!
! LCVStfemAlgorithm2_ uses the method of TDGAlgorithm2_ and gives its
! coefficients in scaled form. With scalingOpt = "I" (no scaling):
!
!- massMatCoeff = mt, dampMatCoeff = ct and stiffMatCoeff = kt of
!  TDGAlgorithm2_ (ct = INT T T^T, kt = INT T bt^T)
!- at, tat, bt, bt_right, wmt, rhs_m_v1, rhs_k_u1, dis, vel, acc,
!  jumpVel and initialGuess equal the ones of TDGAlgorithm2_
!- bt_left = alpha wmt T(tn), which is bt at tn. So jumpDis(4:) is
!  bt_left, and it is zero for alpha = 0: the displacement is then
!  continuous.
!
! For "M" and "K" every coefficient is forceCoeff times the one of "I",
! with massMatCoeff = I for "M" and stiffMatCoeff = I for "K".
!
! The time element is a Lagrange element on [2, 2.4]. The test checks
! orders 1, 2 and 3 with alpha = 0, 0.3, 0.7 and 1.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LCVStfemAlgorithm2_Class, ONLY: LCVStfemAlgorithm2_
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE TDGAlgorithm2_Class, ONLY: TDGAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [2.0_DFP, 2.4_DFP]
REAL(DFP), PARAMETER :: alphas(4) = [0.0_DFP, 0.3_DFP, 0.7_DFP, &
                                     1.0_DFP]
TYPE(LCVStfemAlgorithm2_) :: obj, objI
TYPE(TDGAlgorithm2_) :: tdg
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd
INTEGER(I4B) :: order, ia
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)

DO order = 1, 3
  CALL GetTimeShapeData(order, fe, elemsd, facetElemsd)
  DO ia = 1, SIZE(alphas)
    label = "order "//CHAR(48 + order)//", alpha "// &
            CHAR(48 + NINT(10 * alphas(ia)))//"/10"
    CALL tdg%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                      alpha=alphas(ia))
    CALL objI%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                       scalingOpt="I", fe=fe, alpha=alphas(ia))

    ! Test 1: scaling "I" against TDGAlgorithm2_
    CALL CompareTDG(label)

    ! Test 2: scaling "M"
    CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                      scalingOpt="M", fe=fe, alpha=alphas(ia))
    CALL OK(Same2(obj%forceCoeff, objI%mt_inv), label//": M: forceCoeff")
    CALL CompareScaled(label//": M")

    ! Test 3: scaling "K"
    CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                      scalingOpt="K", fe=fe, alpha=alphas(ia))
    CALL OK(Same2(MATMUL(obj%forceCoeff, objI%st), Eye(obj%nrow)), &
            label//": K: forceCoeff = st_inv")
    CALL CompareScaled(label//": K")
  END DO
END DO

CALL obj%DEALLOCATE()
CALL objI%DEALLOCATE()
CALL tdg%DEALLOCATE()
CALL fe%DEALLOCATE()

CONTAINS

! Compares objI (scaling "I") with tdg
SUBROUTINE CompareTDG(label)
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B) :: n

  n = objI%nrow
  CALL OK(Same2(objI%forceCoeff, Eye(n)), label//": I: forceCoeff = I")
  CALL OK(Same2(objI%massMatCoeff, tdg%mt), label//": I: massMatCoeff")
  CALL OK(Same2(objI%dampMatCoeff, tdg%ct), label//": I: dampMatCoeff")
  CALL OK(Same2(objI%stiffMatCoeff, tdg%kt), &
          label//": I: stiffMatCoeff")
  CALL OK(Same2(objI%wmt, tdg%wmt), label//": wmt")
  CALL OK(Same1(objI%at, tdg%at), label//": at")
  CALL OK(ABS(objI%at_right - tdg%at_right) .LT. tol, label//": at_right")
  CALL OK(Same1(objI%tat, tdg%tat), label//": tat")
  CALL OK(Same2(objI%bt, tdg%bt), label//": bt")
  CALL OK(Same1(objI%bt_right, tdg%bt_right), label//": bt_right")
  CALL OK(Same1(objI%bt_left, &
                objI%alpha * MATMUL(objI%wmt, facetElemsd%N(1:n, 1))), &
          label//": bt_left = alpha wmt T(tn)")
  CALL OK(Same1(objI%rhs_m_v1, tdg%rhs_m_v1), label//": I: rhs_m_v1")
  CALL OK(Same1(objI%rhs_k_u1, tdg%rhs_k_u1), label//": I: rhs_k_u1")
  CALL OK(Same1(objI%dis, tdg%dis), label//": dis")
  CALL OK(Same1(objI%vel, tdg%vel), label//": vel")
  CALL OK(Same1(objI%acc, tdg%acc), label//": acc")
  CALL OK(Same1(objI%jumpVel, tdg%jumpVel), label//": jumpVel")
  CALL OK(Same1(objI%initialGuess, tdg%initialGuess), &
          label//": initialGuess")
  CALL OK(ABS(objI%jumpDis(1) - (objI%at_left - 1.0_DFP)) .LT. tol, &
          label//": jumpDis(1) = at_left - 1")
  CALL OK(Same1(objI%jumpDis(4:n + 3), objI%bt_left), &
          label//": jumpDis(4:) = bt_left")
  IF (ABS(objI%alpha) .LT. tol) THEN
    CALL OK(ALL(ABS(objI%jumpDis) .LT. tol), label//": jumpDis = 0")
    CALL OK(ALL(objI%jumpDis_zero), label//": jumpDis_zero")
  END IF
END SUBROUTINE CompareTDG

! Compares obj (scaling "M" or "K") with forceCoeff times objI
SUBROUTINE CompareScaled(label)
  CHARACTER(*), INTENT(IN) :: label

  REAL(DFP), ALLOCATABLE :: p(:, :)

  p = obj%forceCoeff
  CALL OK(Same2(obj%massMatCoeff, MATMUL(p, objI%massMatCoeff)), &
          label//": massMatCoeff")
  CALL OK(Same2(obj%dampMatCoeff, MATMUL(p, objI%dampMatCoeff)), &
          label//": dampMatCoeff")
  CALL OK(Same2(obj%stiffMatCoeff, MATMUL(p, objI%stiffMatCoeff)), &
          label//": stiffMatCoeff")
  CALL OK(Same1(obj%rhs_m_v1, MATMUL(p, objI%rhs_m_v1)), &
          label//": rhs_m_v1")
  CALL OK(Same1(obj%rhs_k_u1, MATMUL(p, objI%rhs_k_u1)), &
          label//": rhs_k_u1")
  IF (obj%scalingOpt .EQ. "M") THEN
    CALL OK(Same2(obj%massMatCoeff, Eye(obj%nrow)), &
            label//": massMatCoeff = I")
  ELSE
    CALL OK(Same2(obj%stiffMatCoeff, Eye(obj%nrow)), &
            label//": stiffMatCoeff = I")
  END IF
  CALL OK(Same1(obj%dis, objI%dis) .AND. Same1(obj%jumpDis, objI%jumpDis), &
          label//": update coefficients do not depend on scalingOpt")
END SUBROUTINE CompareScaled

! Identity matrix of size n
FUNCTION Eye(n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans(n, n)

  INTEGER(I4B) :: ii

  ans = 0.0_DFP
  DO ii = 1, n
    ans(ii, ii) = 1.0_DFP
  END DO
END FUNCTION Eye

! True if a and b have the same shape and values within tol
FUNCTION Same1(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION Same1

! True if a and b have the same shape and values within tol
FUNCTION Same2(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:, :), b(:, :)
  LOGICAL(LGT) :: ans

  ans = ALL(SHAPE(a) .EQ. SHAPE(b))
  IF (ans) ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION Same2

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
