!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Initiate of TDGAlgorithm2_
!
! Initiate takes the shape data of a time element, its facets and the
! time element itself. The test uses a Lagrange element in time on
! [t1, t2] with h = t2 - t1 = 0.5.
!
! For order 1 and alpha = 1:
!
!- ct = h/6 [2, 1; 1, 2], mt = [1/2, 1/2; -1/2, 1/2], wt = inverse of mt
!- kt = ct wt ct = h^2/36 [5, 1; 7, 5]
!- dis(1) = 1, dis(4:5) = [h/2, h/2], jumpDis(1) = 0,
!  jumpDis(4:5) = h/6 [1, -1], rhs_k_u1 = -[h/2, h/2]
!- vel(4:5) = [0, 1], jumpVel(2) = -1, jumpVel(4:5) = [1, 0],
!  acc(4:5) = [-1/h, 1/h], rhs_m_v1 = [1, 0]
!
! For order 1 and alpha = 0, bt is the integral of the shape functions
! from t1, so kt = h^2/24 [3, 1; 5, 3]. kt is linear in alpha.
!
! For order 2 the test checks properties that hold for any order:
! kt = ct wt ct for alpha = 1, dis(1) = 1, SUM(dis(4:)) = h,
! SUM(rhs_k_u1) = -h, and the row sums of kt do not depend on alpha.
! jumpDis(1) is zero up to round-off, and its zero flag is true.
!
! The arrays are allocated for the order of each call. The test also
! uses 26 quadrature points and 21 shape functions, more than the old
! fixed sizes allowed.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE TDGAlgorithm2_Class, ONLY: TDGAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [1.0_DFP, 1.5_DFP]
REAL(DFP), PARAMETER :: h = 0.5_DFP
TYPE(TDGAlgorithm2_) :: obj
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd

CALL e%SetQuietMode(math%yes)

! Test 1: order 1, alpha = 1, exact values
CALL Test1()

! Test 2: order 1, alpha = 0 and alpha = 0.5
CALL Test2()

! Test 3: Initiate without alpha keeps the stored alpha
CALL Test3()

! Test 4: order 2, properties for alpha = 1 and alpha = 0
CALL Test4()

! Test 5: order 2 then order 1 leaves no old values
CALL Test5()

! Test 6: more quadrature points and shape functions than before
CALL Test6()

CALL obj%DEALLOCATE()
CALL fe%DEALLOCATE()

CONTAINS

! Test 1: order 1, alpha = 1, exact values
SUBROUTINE Test1()
  CALL GetTimeShapeData(1_I4B, fe, elemsd, facetElemsd)
  CALL OK(.NOT. obj%IsInitiated(), "order 1: not initiated before")
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                    alpha=1.0_DFP)
  CALL OK(obj%IsInitiated(), "order 1: initiated")
  CALL OK(obj%nrow .EQ. 2, "order 1: nrow = 2")
  CALL OK(obj%ncol .EQ. 2, "order 1: ncol = 2")
  CALL OK(ABS(obj%alpha - 1.0_DFP) .LT. tol, "order 1: alpha = 1")

  CALL OK(Same2(obj%ct(1:2, 1:2), h / 6.0_DFP * &
                RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2])), &
          "order 1: ct")
  ! RESHAPE fills by columns
  CALL OK(Same2(obj%mt(1:2, 1:2), &
                RESHAPE([0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP], [2, 2])), &
          "order 1: mt")
  CALL OK(Same2(obj%wt(1:2, 1:2), &
                RESHAPE([1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 2])), &
          "order 1: wt")
  CALL OK(Same2(obj%kt(1:2, 1:2), h**2 / 36.0_DFP * &
                RESHAPE([5.0_DFP, 7.0_DFP, 1.0_DFP, 5.0_DFP], [2, 2])), &
          "order 1: kt")

  CALL OK(Same1(obj%dis(1:5), [1.0_DFP, 0.0_DFP, 0.0_DFP, h / 2, h / 2]), &
          "order 1: dis")
  CALL OK(Same1(obj%jumpDis(1:5), [0.0_DFP, 0.0_DFP, 0.0_DFP, &
                                   h / 6, -h / 6]), "order 1: jumpDis")
  CALL OK(Same1(obj%vel(1:5), [0.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, &
                               1.0_DFP]), "order 1: vel")
  CALL OK(Same1(obj%jumpVel(1:5), [0.0_DFP, -1.0_DFP, 0.0_DFP, 1.0_DFP, &
                                   0.0_DFP]), "order 1: jumpVel")
  CALL OK(Same1(obj%acc(1:5), [0.0_DFP, 0.0_DFP, 0.0_DFP, -1.0_DFP / h, &
                               1.0_DFP / h]), "order 1: acc")
  CALL OK(Same1(obj%rhs_m_v1(1:2), [1.0_DFP, 0.0_DFP]), &
          "order 1: rhs_m_v1")
  CALL OK(Same1(obj%rhs_k_u1(1:2), [-h / 2, -h / 2]), &
          "order 1: rhs_k_u1")
  CALL OK(ALL(ABS(obj%rhs_m_u1) .LT. tol), "order 1: rhs_m_u1 = 0")
  CALL OK(ALL(ABS(obj%rhs_k_v1) .LT. tol), "order 1: rhs_k_v1 = 0")
  CALL OK(ALL(ABS(obj%rhs_c_u1) .LT. tol), "order 1: rhs_c_u1 = 0")
  CALL OK(ALL(ABS(obj%initialGuess - [0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                                      0.0_DFP]) .LT. tol), &
          "order 1: initialGuess = [0, 1, 0, 0, 0]")
  CALL CheckFlags(obj, "order 1")
  CALL CheckSizes(obj, 2_I4B, elemsd%nips, "order 1")
END SUBROUTINE Test1

! Test 2: order 1, alpha = 0 and alpha = 0.5
SUBROUTINE Test2()
  REAL(DFP) :: kt0(2, 2), kt1(2, 2)

  kt1 = h**2 / 36.0_DFP * RESHAPE([5.0_DFP, 7.0_DFP, 1.0_DFP, 5.0_DFP], &
                                  [2, 2])
  kt0 = h**2 / 24.0_DFP * RESHAPE([3.0_DFP, 5.0_DFP, 1.0_DFP, 3.0_DFP], &
                                  [2, 2])

  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                    alpha=0.0_DFP)
  CALL OK(Same2(obj%kt(1:2, 1:2), kt0), "order 1, alpha = 0: kt")

  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                    alpha=0.5_DFP)
  CALL OK(Same2(obj%kt(1:2, 1:2), 0.5_DFP * (kt0 + kt1)), &
          "order 1, alpha = 0.5: kt is the mean")
END SUBROUTINE Test2

! Test 3: Initiate without alpha keeps the stored alpha
SUBROUTINE Test3()
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe)
  CALL OK(ABS(obj%alpha - 0.5_DFP) .LT. tol, "alpha stays 0.5")
END SUBROUTINE Test3

! Test 4: order 2, properties for alpha = 1 and alpha = 0
SUBROUTINE Test4()
  REAL(DFP) :: ct(3, 3), wt(3, 3), rowSum1(3)

  CALL GetTimeShapeData(2_I4B, fe, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                    alpha=1.0_DFP)
  CALL OK(obj%nrow .EQ. 3, "order 2: nrow = 3")

  ct = obj%ct(1:3, 1:3)
  wt = obj%wt(1:3, 1:3)
  CALL OK(Same2(MATMUL(wt, obj%mt(1:3, 1:3)), Identity3()), &
          "order 2: wt is the inverse of mt")
  CALL OK(Same2(obj%kt(1:3, 1:3), MATMUL(ct, MATMUL(wt, ct))), &
          "order 2, alpha = 1: kt = ct wt ct")
  CALL OK(ABS(obj%dis(1) - 1.0_DFP) .LT. tol, "order 2: dis(1) = 1")
  CALL OK(ABS(obj%jumpDis(1)) .LT. tol, "order 2: jumpDis(1) = 0")
  CALL OK(ABS(SUM(obj%dis(4:6)) - h) .LT. tol, "order 2: SUM(dis(4:)) = h")
  CALL OK(ABS(SUM(obj%jumpDis(4:6))) .LT. tol, &
          "order 2: SUM(jumpDis(4:)) = 0")
  CALL OK(ABS(SUM(obj%rhs_k_u1(1:3)) + h) .LT. tol, &
          "order 2: SUM(rhs_k_u1) = -h")
  CALL OK(obj%jumpDis_zero(1), "order 2: jumpDis_zero(1) is true")
  CALL CheckSizes(obj, 3_I4B, elemsd%nips, "order 2")
  CALL CheckFlags(obj, "order 2")

  rowSum1 = SUM(obj%kt(1:3, 1:3), dim=2)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                    alpha=0.0_DFP)
  CALL OK(Same1(SUM(obj%kt(1:3, 1:3), dim=2), rowSum1), &
          "order 2: row sums of kt do not depend on alpha")
END SUBROUTINE Test4

! Test 5: order 2 then order 1 leaves no old values
SUBROUTINE Test5()
  CALL GetTimeShapeData(2_I4B, fe, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                    alpha=1.0_DFP)
  CALL GetTimeShapeData(1_I4B, fe, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe)
  CALL CheckSizes(obj, 2_I4B, elemsd%nips, "order 2 then 1")
  CALL OK(Same1(obj%dis, [1.0_DFP, 0.0_DFP, 0.0_DFP, h / 2, h / 2]), &
          "order 2 then 1: dis")
END SUBROUTINE Test5

! Test 6: more quadrature points and shape functions than before
SUBROUTINE Test6()
  REAL(DFP), ALLOCATABLE :: ct(:, :), wt(:, :), kt(:, :)

  ! order 3 with 26 quadrature points, the old limit was 21
  CALL GetTimeShapeData(3_I4B, fe, elemsd, facetElemsd, quadOrder=50_I4B)
  CALL OK(elemsd%nips .GT. 21, "order 3: more than 21 points")
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                    alpha=1.0_DFP)
  CALL CheckSizes(obj, 4_I4B, elemsd%nips, "order 3, many points")
  ct = obj%ct
  wt = obj%wt
  kt = obj%kt
  CALL OK(Same2(kt, MATMUL(ct, MATMUL(wt, ct))), &
          "order 3, many points: kt = ct wt ct")

  ! order 20 has 21 shape functions, the old limit was 20
  CALL GetTimeShapeData(20_I4B, fe, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe)
  CALL CheckSizes(obj, 21_I4B, elemsd%nips, "order 20")
  CALL OK(ABS(SUM(obj%ct) - h) .LT. 1.0E-8_DFP, "order 20: SUM(ct) = h")
  CALL OK(ABS(obj%dis(1) - 1.0_DFP) .LT. 1.0E-6_DFP, "order 20: dis(1) = 1")
END SUBROUTINE Test6

! Checks the sizes of the coefficient arrays
SUBROUTINE CheckSizes(obj, nnt, nips, label)
  TYPE(TDGAlgorithm2_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: nnt, nips
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(SIZE(obj%dis) .EQ. nnt + 3, label//": SIZE(dis)")
  CALL OK(SIZE(obj%jumpVel_zero) .EQ. nnt + 3, label//": SIZE(jumpVel_zero)")
  CALL OK(ALL(SHAPE(obj%kt) .EQ. [nnt, nnt]), label//": SHAPE(kt)")
  CALL OK(ALL(SHAPE(obj%bt) .EQ. [nnt, nips]), label//": SHAPE(bt)")
  CALL OK(SIZE(obj%at) .EQ. nips, label//": SIZE(at)")
  CALL OK(SIZE(obj%rhs_k_u1) .EQ. nnt, label//": SIZE(rhs_k_u1)")
  CALL OK(SIZE(obj%rhs_c_a1_zero) .EQ. nnt, label//": SIZE(rhs_c_a1_zero)")
END SUBROUTINE CheckSizes

! Lagrange time element on times, its shape data and facet shape data
SUBROUTINE GetTimeShapeData(order, fe, elemsd, facetElemsd, quadOrder)
  INTEGER(I4B), INTENT(IN) :: order
  TYPE(OneDimLagrangeFE_), INTENT(INOUT) :: fe
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd, facetElemsd
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadOrder

  TYPE(ElemShapeData_) :: geoelemsd
  TYPE(QuadraturePoint_) :: quad
  INTEGER(I4B) :: qorder

  qorder = 2 * order + 2
  IF (PRESENT(quadOrder)) qorder = quadOrder
  CALL fe%DEALLOCATE()
  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=order, quadratureIsOrder=.TRUE., &
                   quadratureOrder=qorder)
  CALL fe%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                     geoelemsd=geoelemsd, quad=quad)
  CALL fe%GetGlobalTimeFacetElemShapeData(elemsd=facetElemsd, &
                                          times=times, geoelemsd=geoelemsd)
END SUBROUTINE GetTimeShapeData

! Checks that the zero flags agree with the coefficients
SUBROUTINE CheckFlags(obj, label)
  TYPE(TDGAlgorithm2_), INTENT(IN) :: obj
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(Agree(obj%dis, obj%dis_zero), label//": dis_zero")
  CALL OK(Agree(obj%vel, obj%vel_zero), label//": vel_zero")
  CALL OK(Agree(obj%acc, obj%acc_zero), label//": acc_zero")
  CALL OK(Agree(obj%jumpDis, obj%jumpDis_zero), label//": jumpDis_zero")
  CALL OK(Agree(obj%jumpVel, obj%jumpVel_zero), label//": jumpVel_zero")
  CALL OK(Agree(obj%rhs_m_v1, obj%rhs_m_v1_zero), label//": rhs_m_v1_zero")
  CALL OK(Agree(obj%rhs_k_u1, obj%rhs_k_u1_zero), label//": rhs_k_u1_zero")
END SUBROUTINE CheckFlags

! 3 x 3 identity matrix
FUNCTION Identity3() RESULT(ans)
  REAL(DFP) :: ans(3, 3)
  INTEGER(I4B) :: i

  ans = 0.0_DFP
  DO i = 1, 3
    ans(i, i) = 1.0_DFP
  END DO
END FUNCTION Identity3

! True if flag is set exactly where a is zero
FUNCTION Agree(a, flag) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  LOGICAL(LGT), INTENT(IN) :: flag(:)
  LOGICAL(LGT) :: ans

  ans = ALL(flag .EQV. (ABS(a) .LT. tol))
END FUNCTION Agree

! True if a and b are equal within tol
FUNCTION Same1(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION Same1

! True if a and b are equal within tol
FUNCTION Same2(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:, :), b(:, :)
  LOGICAL(LGT) :: ans

  ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION Same2

END PROGRAM main
