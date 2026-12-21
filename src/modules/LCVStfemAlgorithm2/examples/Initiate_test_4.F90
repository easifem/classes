!> author: Shion Shimizu
! date: 2026-12-20
! summary: Interpolated nodal displacement of LCVStfemAlgorithm2_
!
! Initiate fills two sets of coefficients of the displacement in the
! time basis:
!
!- stdisp_u0, stdisp_sol: L2 projection of u onto T
!- stdispInterp_u0, stdispInterp_sol: interpolant of u, exact at nnt
!  points xi_k
!
! For a Lagrange time element the points are its interpolation points,
! so row k of stdispInterp_sol is bt at xi_k and stdispInterp_u0 = 1:
! the exact displacement at the time nodes. For a hierarchical or
! orthogonal element the points are equidistant in [-1, 1]. In both
! cases tn and tn+1 are among the points, so
!
!- T(tn) . uInterp = at_left u0 + bt_left . sol, the displacement at tn+
!- T(tn+1) . uInterp = dis(1) u0 + dis(4:) . sol, the update
!
! For alpha = 1 the displacement is in the span of T, so the interpolant
! is the projection, also without fe. For alpha < 1 they differ.
!
! The test checks orders 1, 2 and 3 with alpha = 0, 0.5 and 1.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LCVStfemAlgorithm2_Class, ONLY: LCVStfemAlgorithm2_
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE OneDimOrthogonalFE_Class, ONLY: OneDimOrthogonalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: times(2) = [2.0_DFP, 2.4_DFP]
REAL(DFP), PARAMETER :: alphas(3) = [0.0_DFP, 0.5_DFP, 1.0_DFP]
CHARACTER(12), PARAMETER :: bases(3) = ["Lagrange    ", "Hierarchical", &
                                        "Orthogonal  "]
TYPE(LCVStfemAlgorithm2_) :: obj
TYPE(OneDimLagrangeFE_), TARGET :: lfe
TYPE(OneDimHierarchicalFE_), TARGET :: hfe
TYPE(OneDimOrthogonalFE_), TARGET :: ofe
CLASS(AbstractOneDimFE_), POINTER :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd
INTEGER(I4B) :: order, ia, ib
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)

DO ib = 1, SIZE(bases)
  SELECT CASE (ib)
  CASE (1)
    fe => lfe
  CASE (2)
    fe => hfe
  CASE DEFAULT
    fe => ofe
  END SELECT

  DO order = 1, 3
    CALL GetTimeShapeData(TRIM(bases(ib)), order)
    DO ia = 1, SIZE(alphas)
      label = TRIM(bases(ib))//", order "//CHAR(48 + order)// &
              ", alpha "//CHAR(48 + NINT(10 * alphas(ia)))//"/10"
      CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                        alpha=alphas(ia))
      CALL CheckInterp(label, ib .EQ. 1)
    END DO
  END DO
  CALL fe%DEALLOCATE()
END DO

! alpha = 1 without fe: the interpolant is the projection
CALL GetTimeShapeData("Lagrange", 2_I4B)
CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, alpha=math%one)
CALL OK(Near2(obj%stdispInterp_sol, obj%stdisp_sol) .AND. &
        Near1(obj%stdispInterp_u0, obj%stdisp_u0), &
        "alpha 1 without fe: interpolant = projection")

! Deallocate frees the new arrays
CALL obj%DEALLOCATE()
CALL OK(.NOT. (ALLOCATED(obj%stdispInterp_u0) .OR. &
               ALLOCATED(obj%stdispInterp_sol)), &
        "Deallocate: stdispInterp_* freed")
CALL lfe%DEALLOCATE()

CONTAINS

! Checks stdispInterp_* of obj; isLagrange is true for lfe
SUBROUTINE CheckInterp(label, isLagrange)
  CHARACTER(*), INTENT(IN) :: label
  LOGICAL(LGT), INTENT(IN) :: isLagrange

  INTEGER(I4B) :: n, nrow, ncol, k
  REAL(DFP) :: xij(3, 10), bmat(4, 10)
  REAL(DFP), ALLOCATABLE :: tn(:), tn1(:)

  n = obj%nrow
  tn = facetElemsd%N(1:n, 1)
  tn1 = facetElemsd%N(1:n, 2)

  CALL OK(ALL(SHAPE(obj%stdispInterp_sol) .EQ. [n, n]) .AND. &
          SIZE(obj%stdispInterp_u0) .EQ. n, label//": shapes")
  CALL OK(Near1(MATMUL(tn, obj%stdispInterp_sol), obj%bt_left) .AND. &
          ABS(DOT_PRODUCT(tn, obj%stdispInterp_u0) - obj%at_left) &
          .LT. tol, label//": exact at tn")
  CALL OK(Near1(MATMUL(tn1, obj%stdispInterp_sol), obj%dis(4:n + 3)) &
          .AND. ABS(DOT_PRODUCT(tn1, obj%stdispInterp_u0) - obj%dis(1)) &
          .LT. tol, label//": exact at tn+1")

  IF (isLagrange) THEN
    ! row k is the displacement at node k
    CALL fe%GetInterpolationPoints(xij=xij, nrow=nrow, ncol=ncol)
    CALL obj%GetBt_(fe=fe, xi=xij(1, 1:ncol), ans=bmat, nrow=nrow, &
                    ncol=ncol)
    DO k = 1, n
      CALL OK(Near1(obj%stdispInterp_sol(k, :), bmat(1:n, k)) .AND. &
              ABS(obj%stdispInterp_u0(k) - 1.0_DFP) .LT. tol, &
              label//": node "//CHAR(48 + k)//" is exact")
    END DO
  END IF

  IF (ABS(obj%alpha - 1.0_DFP) .LT. tol) THEN
    CALL OK(Near2(obj%stdispInterp_sol, obj%stdisp_sol), &
            label//": interpolant = projection")
  ELSE
    CALL OK(.NOT. Near2(obj%stdispInterp_sol, obj%stdisp_sol), &
            label//": interpolant /= projection")
  END IF
END SUBROUTINE CheckInterp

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

! Time element of the given basis on times, its shape data and facet
! shape data
SUBROUTINE GetTimeShapeData(basis, order)
  CHARACTER(*), INTENT(IN) :: basis
  INTEGER(I4B), INTENT(IN) :: order

  TYPE(ElemShapeData_) :: geoelemsd
  TYPE(QuadraturePoint_) :: quad

  CALL fe%DEALLOCATE()
  CALL fe%Initiate(baseContinuity="H1", baseInterpolation=basis, &
                   order=order, quadratureIsOrder=.TRUE., &
                   quadratureOrder=2 * order + 2)
  CALL fe%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                     geoelemsd=geoelemsd, quad=quad)
  CALL fe%GetGlobalTimeFacetElemShapeData(elemsd=facetElemsd, &
                                          times=times, geoelemsd=geoelemsd)
END SUBROUTINE GetTimeShapeData

END PROGRAM main
