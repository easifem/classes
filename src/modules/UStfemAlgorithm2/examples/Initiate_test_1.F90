!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate of UStfemAlgorithm2_
!
! Initiate takes the shape data of a time element and of its two end
! points (facets). The test uses a Lagrange element in time on
! [t1, t2] = [1, 1.5], so h = t2 - t1 = 0.5.
!
! For order 1, Tn = [1, 0] and Tn+1 = [0, 1] are the shape functions
! at t1 and t2:
!
!- kt = h/6 [2, 1; 1, 2], kt_inv = [8, -4; -4, 8]
!- mt = [1/2, 1/2; -1/2, 1/2]
!- vel = [4, 0, 0, -6, 2], acc = [24, 0, 0, -24, 0],
!  dis = [0, 0, 0, 0, 1]
!- jumpDis = [-1, 0, 0, 1, 0], jumpVel = [-8, -1, 0, 6, 2],
!  initialGuess = [1, 0, 0, 0, 0]
!
! scalingOpt "I" gives forceCoeff = I, massMatCoeff = mt kt_inv mt,
! dampMatCoeff = mt and stiffMatCoeff = kt. scalingOpt "K" multiplies
! every coefficient by kt_inv. scalingOpt "M" multiplies every
! coefficient by the inverse of mt kt_inv mt, so massMatCoeff = I.
!
! For order 2 the test checks properties that hold for any order:
! the coefficients of "K" and "M" are forceCoeff times the
! coefficients of "I", and the update coefficients do not depend on
! scalingOpt. The jumps are zero for a displacement that is a
! polynomial of degree at most 1 in time: sol holds its nodal values, un
! and vn its value and slope at t1.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
USE UStfemAlgorithm2_Class, ONLY: UStfemAlgorithm2_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [1.0_DFP, 1.5_DFP]
REAL(DFP), PARAMETER :: h = 0.5_DFP
TYPE(UStfemAlgorithm2_) :: obj
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd

CALL e%SetQuietMode(math%yes)

CALL GetTimeShapeData(1_I4B, fe, elemsd, facetElemsd)

! Test 1: order 1, scalingOpt "I", exact values
CALL Test1()

! Test 2: order 1, scalingOpt "K", exact values
CALL Test2()

! Test 3: order 1, scalingOpt "M", exact values
CALL Test3()

! Test 4: scalingOpt is optional, default "M", lower case accepted
CALL Test4()

! Test 5: order 2, relations between the scaling options
CALL Test5()

! Test 6: order 2 then order 1 resizes the arrays
CALL Test6()

CALL obj%DEALLOCATE()
CALL fe%DEALLOCATE()

CONTAINS

! Test 1: order 1, scalingOpt "I", exact values
SUBROUTINE Test1()
  CALL OK(.NOT. obj%IsInitiated(), "I: not initiated before")
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="I")
  CALL OK(obj%IsInitiated(), "I: initiated")
  CALL OK(obj%scalingOpt .EQ. "I", "I: scalingOpt")
  CALL OK(obj%nrow .EQ. 2, "I: nrow = 2")
  CALL OK(obj%ncol .EQ. 2, "I: ncol = 2")

  ! RESHAPE fills by columns
  CALL OK(Same2(obj%kt, h / 6.0_DFP * &
                RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2])), &
          "I: kt")
  CALL OK(Same2(obj%kt_inv, &
                RESHAPE([8.0_DFP, -4.0_DFP, -4.0_DFP, 8.0_DFP], [2, 2])), &
          "I: kt_inv")
  CALL OK(Same2(obj%mt, &
                RESHAPE([0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP], [2, 2])), &
          "I: mt")

  CALL OK(Same2(obj%forceCoeff, Identity(2_I4B)), "I: forceCoeff")
  CALL OK(Same2(obj%massMatCoeff, &
                RESHAPE([0.0_DFP, -6.0_DFP, 2.0_DFP, 0.0_DFP], [2, 2])), &
          "I: massMatCoeff")
  CALL OK(Same2(obj%dampMatCoeff, obj%mt), "I: dampMatCoeff = mt")
  CALL OK(Same2(obj%stiffMatCoeff, obj%kt), "I: stiffMatCoeff = kt")

  CALL OK(Same1(obj%rhs_m_v1, [1.0_DFP, 0.0_DFP]), "I: rhs_m_v1")
  CALL OK(Same1(obj%rhs_m_u1, [2.0_DFP, -6.0_DFP]), "I: rhs_m_u1")
  CALL OK(Same1(obj%rhs_c_u1, [1.0_DFP, 0.0_DFP]), "I: rhs_c_u1")
  CALL OK(ALL(ABS(obj%rhs_c_v1) .LT. tol), "I: rhs_c_v1 = 0")
  CALL OK(ALL(ABS(obj%rhs_k_u1) .LT. tol), "I: rhs_k_u1 = 0")
  CALL OK(ALL(ABS(obj%rhs_k_v1) .LT. tol), "I: rhs_k_v1 = 0")

  CALL CheckUpdateOrder1("I")
  CALL CheckFlags("I")
END SUBROUTINE Test1

! Test 2: order 1, scalingOpt "K", exact values
SUBROUTINE Test2()
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="K")
  CALL OK(obj%scalingOpt .EQ. "K", "K: scalingOpt")

  CALL OK(Same2(obj%forceCoeff, obj%kt_inv), "K: forceCoeff = kt_inv")
  CALL OK(Same2(obj%massMatCoeff, &
                RESHAPE([24.0_DFP, -48.0_DFP, 16.0_DFP, -8.0_DFP], &
                        [2, 2])), "K: massMatCoeff")
  CALL OK(Same2(obj%dampMatCoeff, &
                RESHAPE([6.0_DFP, -6.0_DFP, 2.0_DFP, 2.0_DFP], [2, 2])), &
          "K: dampMatCoeff = kt_inv mt")
  CALL OK(Same2(obj%stiffMatCoeff, Identity(2_I4B)), "K: stiffMatCoeff")

  CALL OK(Same1(obj%rhs_m_v1, [8.0_DFP, -4.0_DFP]), "K: rhs_m_v1")
  CALL OK(Same1(obj%rhs_m_u1, [40.0_DFP, -56.0_DFP]), "K: rhs_m_u1")
  CALL OK(Same1(obj%rhs_c_u1, [8.0_DFP, -4.0_DFP]), "K: rhs_c_u1")
  CALL OK(ALL(ABS(obj%rhs_c_v1) .LT. tol), "K: rhs_c_v1 = 0")
  CALL OK(ALL(ABS(obj%rhs_k_u1) .LT. tol), "K: rhs_k_u1 = 0")
  CALL OK(ALL(ABS(obj%rhs_k_v1) .LT. tol), "K: rhs_k_v1 = 0")

  CALL CheckUpdateOrder1("K")
  CALL CheckFlags("K")
END SUBROUTINE Test2

! Test 3: order 1, scalingOpt "M", exact values
SUBROUTINE Test3()
  REAL(DFP) :: s(2, 2)

  ! s = inverse of mt kt_inv mt
  s = RESHAPE([0.0_DFP, 0.5_DFP, -1.0_DFP / 6.0_DFP, 0.0_DFP], [2, 2])

  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="M")
  CALL OK(obj%scalingOpt .EQ. "M", "M: scalingOpt")

  CALL OK(Same2(obj%mt_inv, &
                RESHAPE([1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 2])), &
          "M: mt_inv")
  CALL OK(Same2(obj%forceCoeff, s), "M: forceCoeff")
  CALL OK(Same2(obj%massMatCoeff, Identity(2_I4B)), "M: massMatCoeff")
  CALL OK(Same2(obj%dampMatCoeff, &
                RESHAPE([1.0_DFP / 12.0_DFP, 0.25_DFP, &
                         -1.0_DFP / 12.0_DFP, 0.25_DFP], [2, 2])), &
          "M: dampMatCoeff = mt_inv kt")
  CALL OK(Same2(obj%stiffMatCoeff, MATMUL(s, obj%kt)), &
          "M: stiffMatCoeff")

  CALL OK(Same1(obj%rhs_m_v1, [0.0_DFP, 0.5_DFP]), "M: rhs_m_v1")
  CALL OK(Same1(obj%rhs_m_u1, [1.0_DFP, 1.0_DFP]), "M: rhs_m_u1")
  CALL OK(Same1(obj%rhs_c_u1, [0.0_DFP, 0.5_DFP]), "M: rhs_c_u1")
  CALL OK(ALL(ABS(obj%rhs_c_v1) .LT. tol), "M: rhs_c_v1 = 0")

  CALL CheckUpdateOrder1("M")
  CALL CheckFlags("M")
END SUBROUTINE Test3

! Test 4: scalingOpt is optional, default "M", lower case accepted
SUBROUTINE Test4()
  TYPE(UStfemAlgorithm2_) :: obj2

  CALL obj2%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL OK(obj2%scalingOpt .EQ. "M", "no scalingOpt: default M")
  CALL OK(Same2(obj2%massMatCoeff, Identity(2_I4B)), &
          "no scalingOpt: massMatCoeff = I")

  CALL obj2%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                     scalingOpt="k")
  CALL OK(obj2%scalingOpt .EQ. "K", "scalingOpt k: stored as K")
  CALL OK(Same2(obj2%stiffMatCoeff, Identity(2_I4B)), &
          "scalingOpt k: stiffMatCoeff = I")

  ! Initiate without scalingOpt keeps the stored option
  CALL obj2%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL OK(obj2%scalingOpt .EQ. "K", "no scalingOpt: keeps K")
  CALL OK(Same2(obj2%stiffMatCoeff, Identity(2_I4B)), &
          "no scalingOpt: still K scaling")

  CALL obj2%DEALLOCATE()
  CALL OK(.NOT. obj2%IsInitiated(), "Deallocate: not initiated")
END SUBROUTINE Test4

! Test 5: order 2, relations between the scaling options
SUBROUTINE Test5()
  REAL(DFP) :: mI(3, 3), cI(3, 3), kI(3, 3), mvI(3), muI(3), cuI(3)
  REAL(DFP) :: vel(6), acc(6), dis(6), s(3, 3)

  CALL GetTimeShapeData(2_I4B, fe, elemsd, facetElemsd)

  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="I")
  CALL OK(obj%nrow .EQ. 3, "order 2: nrow = 3")
  CALL OK(SIZE(obj%dis) .EQ. 6, "order 2: SIZE(dis) = 6")
  CALL OK(Same2(MATMUL(obj%kt_inv, obj%kt), Identity(3_I4B)), &
          "order 2: kt_inv is the inverse of kt")
  CALL OK(Same2(obj%forceCoeff, Identity(3_I4B)), &
          "order 2, I: forceCoeff = I")
  CALL OK(Same2(obj%massMatCoeff, &
                MATMUL(obj%mt, MATMUL(obj%kt_inv, obj%mt))), &
          "order 2, I: massMatCoeff = mt kt_inv mt")
  CALL OK(ABS(SUM(obj%dis(4:6)) - 1.0_DFP) .LT. tol, &
          "order 2: SUM(dis(4:)) = 1")
  CALL OK(ABS(obj%vel(1) + SUM(obj%vel(4:6))) .LT. 1.0E-8_DFP, &
          "order 2: constant displacement has zero velocity")
  CALL OK(ABS(obj%acc(1) + SUM(obj%acc(4:6))) .LT. 1.0E-8_DFP, &
          "order 2: constant displacement has zero acceleration")
  CALL CheckJumpsOrder2()
  CALL CheckFlags("order 2, I")

  mI = obj%massMatCoeff
  cI = obj%dampMatCoeff
  kI = obj%stiffMatCoeff
  mvI = obj%rhs_m_v1
  muI = obj%rhs_m_u1
  cuI = obj%rhs_c_u1
  vel = obj%vel
  acc = obj%acc
  dis = obj%dis

  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="K")
  s = obj%forceCoeff
  CALL OK(Same2(s, obj%kt_inv), "order 2, K: forceCoeff = kt_inv")
  CALL CheckScaled("order 2, K", s, mI, cI, kI, mvI, muI, cuI, vel, acc, &
                   dis)
  CALL OK(Same2(obj%stiffMatCoeff, Identity(3_I4B)), &
          "order 2, K: stiffMatCoeff = I")

  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="M")
  s = obj%forceCoeff
  CALL OK(Same2(MATMUL(s, mI), Identity(3_I4B)), &
          "order 2, M: forceCoeff is the inverse of mt kt_inv mt")
  CALL CheckScaled("order 2, M", s, mI, cI, kI, mvI, muI, cuI, vel, acc, &
                   dis)
  CALL OK(Same2(obj%massMatCoeff, Identity(3_I4B)), &
          "order 2, M: massMatCoeff = I")
END SUBROUTINE Test5

! Checks coefficients = forceCoeff s times the coefficients of "I"
SUBROUTINE CheckScaled(label, s, mI, cI, kI, mvI, muI, cuI, vel, acc, dis)
  CHARACTER(*), INTENT(IN) :: label
  REAL(DFP), INTENT(IN) :: s(:, :), mI(:, :), cI(:, :), kI(:, :)
  REAL(DFP), INTENT(IN) :: mvI(:), muI(:), cuI(:)
  REAL(DFP), INTENT(IN) :: vel(:), acc(:), dis(:)

  CALL OK(Same2(obj%massMatCoeff, MATMUL(s, mI)), label//": massMatCoeff")
  CALL OK(Same2(obj%dampMatCoeff, MATMUL(s, cI)), label//": dampMatCoeff")
  CALL OK(Same2(obj%stiffMatCoeff, MATMUL(s, kI)), label//": stiffMatCoeff")
  CALL OK(Same1(obj%rhs_m_v1, MATMUL(s, mvI)), label//": rhs_m_v1")
  CALL OK(Same1(obj%rhs_m_u1, MATMUL(s, muI)), label//": rhs_m_u1")
  CALL OK(Same1(obj%rhs_c_u1, MATMUL(s, cuI)), label//": rhs_c_u1")
  CALL OK(Same1(obj%vel, vel), label//": vel does not depend on scaling")
  CALL OK(Same1(obj%acc, acc), label//": acc does not depend on scaling")
  CALL OK(Same1(obj%dis, dis), label//": dis does not depend on scaling")
  CALL CheckJumpsOrder2()
  CALL CheckFlags(label)
END SUBROUTINE CheckScaled

! Checks the jumps and the initial guess of order 2. The time nodes are
! t1, t2 and their midpoint. u(t) = 3 + 2 (t - t1) is linear, so u(t1+)
! = un and its velocity at t1+ is vn = 2: both jumps are zero.
SUBROUTINE CheckJumpsOrder2()
  REAL(DFP) :: x(6), un, vn

  un = 3.0_DFP
  vn = 2.0_DFP
  ! x = [un, vn, an, sol(1), sol(2), sol(3)]
  x = [un, vn, 0.0_DFP, un, un + vn * h, un + vn * h / 2.0_DFP]

  CALL OK(Same1(obj%jumpDis(4:6), facetElemsd%N(1:3, 1)), &
          "order 2: jumpDis(4:) = Tn")
  CALL OK(Same1(obj%jumpDis(1:3), [-1.0_DFP, 0.0_DFP, 0.0_DFP]), &
          "order 2: jumpDis(1:3) = [-1, 0, 0]")
  CALL OK(ABS(DOT_PRODUCT(obj%jumpDis, x)) .LT. 1.0E-8_DFP, &
          "order 2: linear u has no jump of displacement")
  CALL OK(Same1(obj%jumpVel(2:3), [-1.0_DFP, 0.0_DFP]), &
          "order 2: jumpVel(2:3) = [-1, 0]")
  CALL OK(ABS(DOT_PRODUCT(obj%jumpVel, x)) .LT. 1.0E-8_DFP, &
          "order 2: linear u has no jump of velocity")
  CALL OK(Same1(obj%initialGuess, [1.0_DFP, 0.0_DFP, 0.0_DFP, &
                                   0.0_DFP, 0.0_DFP, 0.0_DFP]), &
          "order 2: initialGuess")
END SUBROUTINE CheckJumpsOrder2

! Test 6: order 2 then order 1 resizes the arrays
SUBROUTINE Test6()
  CALL GetTimeShapeData(1_I4B, fe, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="I")
  CALL OK(obj%nrow .EQ. 2, "order 2 then 1: nrow = 2")
  CALL OK(SIZE(obj%dis) .EQ. 5, "order 2 then 1: SIZE(dis) = 5")
  CALL OK(ALL(SHAPE(obj%massMatCoeff) .EQ. [2, 2]), &
          "order 2 then 1: SHAPE(massMatCoeff)")
  CALL CheckUpdateOrder1("order 2 then 1")
END SUBROUTINE Test6

! Checks the update coefficients of order 1, same for every scaling
SUBROUTINE CheckUpdateOrder1(label)
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(Same1(obj%vel, [4.0_DFP, 0.0_DFP, 0.0_DFP, -6.0_DFP, 2.0_DFP]), &
          label//": vel")
  CALL OK(Same1(obj%acc, [24.0_DFP, 0.0_DFP, 0.0_DFP, -24.0_DFP, &
                          0.0_DFP]), label//": acc")
  CALL OK(Same1(obj%dis, [0.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP]), &
          label//": dis")
  CALL OK(Same1(obj%jumpDis, [-1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, &
                              0.0_DFP]), label//": jumpDis")
  CALL OK(Same1(obj%jumpVel, [-8.0_DFP, -1.0_DFP, 0.0_DFP, 6.0_DFP, &
                              2.0_DFP]), label//": jumpVel")
  CALL OK(Same1(obj%initialGuess, [1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, &
                                   0.0_DFP]), label//": initialGuess")
END SUBROUTINE CheckUpdateOrder1

! Checks that the zero flags agree with the coefficients
SUBROUTINE CheckFlags(label)
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(Agree(obj%dis, obj%dis_zero), label//": dis_zero")
  CALL OK(Agree(obj%vel, obj%vel_zero), label//": vel_zero")
  CALL OK(Agree(obj%acc, obj%acc_zero), label//": acc_zero")
  CALL OK(Agree(obj%jumpDis, obj%jumpDis_zero), label//": jumpDis_zero")
  CALL OK(Agree(obj%jumpVel, obj%jumpVel_zero), label//": jumpVel_zero")
  CALL OK(Agree(obj%initialGuess, obj%initialGuess_zero), &
          label//": initialGuess_zero")
  CALL OK(Agree(obj%rhs_m_v1, obj%rhs_m_v1_zero), label//": rhs_m_v1_zero")
  CALL OK(Agree(obj%rhs_m_u1, obj%rhs_m_u1_zero), label//": rhs_m_u1_zero")
  CALL OK(Agree(obj%rhs_c_v1, obj%rhs_c_v1_zero), label//": rhs_c_v1_zero")
  CALL OK(Agree(obj%rhs_k_u1, obj%rhs_k_u1_zero), label//": rhs_k_u1_zero")
END SUBROUTINE CheckFlags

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

! n x n identity matrix
FUNCTION Identity(n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans(n, n)
  INTEGER(I4B) :: i

  ans = 0.0_DFP
  DO i = 1, n
    ans(i, i) = 1.0_DFP
  END DO
END FUNCTION Identity

! True if flag is set exactly where a is zero
FUNCTION Agree(a, flag) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  LOGICAL(LGT), INTENT(IN) :: flag(:)
  LOGICAL(LGT) :: ans

  ans = ALL(flag .EQV. (ABS(a) .LT. tol))
END FUNCTION Agree

! True if a and b agree to a relative tolerance
FUNCTION Same1(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  ans = ALL(ABS(a - b) .LT. tol * MAX(1.0_DFP, MAXVAL(ABS(b))))
END FUNCTION Same1

! True if a and b agree to a relative tolerance
FUNCTION Same2(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:, :), b(:, :)
  LOGICAL(LGT) :: ans

  ans = ALL(ABS(a - b) .LT. tol * MAX(1.0_DFP, MAXVAL(ABS(b))))
END FUNCTION Same2

END PROGRAM main
