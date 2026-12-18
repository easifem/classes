!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate of VStfemAlgorithm2_
!
! Initiate takes the shape data of a time element and of its facets. The
! test builds them from a Lagrange element in time on [t1, t2] with
! h = t2 - t1 = 0.5. The unknowns are the velocity values at the time
! nodes.
!
! For order 1, with T1 = 1 at t1 and T2 = 1 at t2:
!
!- kt = h/6 [2, 1; 1, 2]
!- mt = [1/2, 1/2; -1/2, 1/2], mt^{-1} = [1, -1; 1, 1]
!- vel(4:5) = [0, 1], dis(1) = 1, dis(4:5) = [h/2, h/2]
!- acc(4:5) = [-1/h, 1/h]
!- jumpVel = [0, -1, 0, 1, 0], jumpDis = [0, 0, 0, h/6, -h/6],
!  initialGuess = [0, 1, 0, 0, 0]
!
! For every scaling option the coefficients are one equation multiplied
! from the left by the same matrix P = forceCoeff:
!
!- massMatCoeff = P mt, dampMatCoeff = P kt
!- stiffMatCoeff = P kt mt^{-1} kt
!- rhs_m_v1 = P T(t1), rhs_k_u1 = -P kt mt^{-1} T(t1)
!
! So the velocity of a one degree of freedom problem under an external
! force does not depend on the scaling option.

PROGRAM main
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
USE VStfemAlgorithm2_Class, ONLY: VStfemAlgorithm2_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [1.0_DFP, 1.5_DFP]
REAL(DFP), PARAMETER :: h = 0.5_DFP
TYPE(VStfemAlgorithm2_) :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd

CALL e%SetQuietMode(math%yes)

! Test 1: order 1, default scaling "M", exact values
CALL Test1()

! Test 2: order 1, scaling "K" (given in lower case)
CALL Test2()

! Test 3: order 1, scaling "I"
CALL Test3()

! Test 4: order 2, scaling "I", sizes and properties
CALL Test4()

! Test 5: Initiate again with order 1 gives the order 1 sizes
CALL Test5()

! Test 6: the scaling options give the same solution, orders 1 to 3
CALL Test6()

! Test 7: acc(1:3) is exactly zero, orders 1 to 4
CALL Test7()

CALL obj%DEALLOCATE()

CONTAINS

! Test 1: order 1, default scaling "M", exact values
SUBROUTINE Test1()
  REAL(DFP) :: eye(2, 2)

  eye = RESHAPE([1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], [2, 2])

  CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)
  CALL OK(.NOT. obj%IsInitiated(), "order 1: not initiated before")
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL OK(obj%IsInitiated(), "order 1: initiated")
  CALL OK(obj%scalingOpt .EQ. "M", "order 1: default scalingOpt = M")
  CALL OK(obj%nrow .EQ. 2, "order 1: nrow = 2")
  CALL OK(obj%ncol .EQ. 2, "order 1: ncol = 2")
  CALL CheckSizes(obj, 2_I4B, "order 1")

  CALL OK(Same2(obj%kt, h / 6.0_DFP * &
                RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2])), &
          "order 1: kt")
  ! RESHAPE fills by columns: mt = [1/2, 1/2; -1/2, 1/2]
  CALL OK(Same2(obj%mt, RESHAPE([0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP], &
                                [2, 2])), "order 1: mt")
  CALL OK(Same2(obj%mt_inv, RESHAPE([1.0_DFP, 1.0_DFP, -1.0_DFP, &
                                     1.0_DFP], [2, 2])), "order 1: mt_inv")

  CALL OK(Same2(obj%massMatCoeff, eye), "M: massMatCoeff = I")
  CALL OK(Same2(obj%forceCoeff, obj%mt_inv), "M: forceCoeff = mt_inv")
  CALL CheckCoeffs(obj, "M")
  CALL CheckUpdate(obj, "M")
  CALL CheckFlags(obj, "M")
END SUBROUTINE Test1

! Test 2: order 1, scaling "K" (given in lower case)
SUBROUTINE Test2()
  REAL(DFP) :: eye(2, 2)

  eye = RESHAPE([1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], [2, 2])

  CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="k")
  CALL OK(obj%scalingOpt .EQ. "K", "K: scalingOpt stored in upper case")
  CALL OK(Same2(obj%stiffMatCoeff, eye), "K: stiffMatCoeff = I")
  CALL CheckCoeffs(obj, "K")
  CALL CheckUpdate(obj, "K")
  CALL CheckFlags(obj, "K")
END SUBROUTINE Test2

! Test 3: order 1, scaling "I"
SUBROUTINE Test3()
  REAL(DFP) :: eye(2, 2)

  eye = RESHAPE([1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], [2, 2])

  CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="I")
  CALL OK(obj%scalingOpt .EQ. "I", "I: scalingOpt")
  CALL OK(Same2(obj%forceCoeff, eye), "I: forceCoeff = I")
  CALL OK(Same2(obj%massMatCoeff, obj%mt), "I: massMatCoeff = mt")
  CALL OK(Same2(obj%dampMatCoeff, obj%kt), "I: dampMatCoeff = kt")
  CALL CheckCoeffs(obj, "I")
  CALL CheckUpdate(obj, "I")
  CALL CheckFlags(obj, "I")
END SUBROUTINE Test3

! Test 4: order 2, scaling "I", sizes and properties
SUBROUTINE Test4()
  CALL GetTimeShapeData(2_I4B, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="I")
  CALL OK(obj%nrow .EQ. 3, "order 2: nrow = 3")
  CALL OK(obj%ncol .EQ. 3, "order 2: ncol = 3")
  CALL CheckSizes(obj, 3_I4B, "order 2")
  CALL OK(ABS(SUM(obj%kt) - h) .LT. tol, "order 2: SUM(kt) = h")
  ! The displacement update integrates the velocity exactly:
  ! for a constant velocity 1, u(t2) = u(t1) + h
  CALL OK(ABS(obj%dis(1) - 1.0_DFP) .LT. tol, "order 2: dis(1) = 1")
  CALL OK(ABS(SUM(obj%dis(4:6)) - h) .LT. tol, &
          "order 2: SUM(dis(4:)) = h")
  CALL OK(ABS(SUM(obj%acc(4:6))) .LT. tol, "order 2: SUM(acc(4:)) = 0")
  CALL CheckJumpsOrder2()
  CALL CheckCoeffs(obj, "order 2")
  CALL CheckFlags(obj, "order 2")
END SUBROUTINE Test4

! Checks the jumps and the initial guess of order 2. The time nodes are
! t1, t2 and their midpoint. With s = t - t1, the velocity v = 2 + 4 s
! and the displacement u = 3 + 2 s + 2 s^2 are in the time space, so
! u(t1+) = un = 3 and v(t1+) = vn = 2: both jumps are zero.
SUBROUTINE CheckJumpsOrder2()
  REAL(DFP) :: x(6)

  ! x = [un, vn, an, sol(1), sol(2), sol(3)], sol = nodal velocities
  x = [3.0_DFP, 2.0_DFP, 0.0_DFP, 2.0_DFP, 2.0_DFP + 4.0_DFP * h, &
       2.0_DFP + 2.0_DFP * h]

  CALL OK(Same1(obj%jumpVel, [0.0_DFP, -1.0_DFP, 0.0_DFP, &
                              facetElemsd%N(1:3, 1)]), &
          "order 2: jumpVel = [0, -1, 0, Tn]")
  CALL OK(Same1(obj%jumpDis(2:3), [0.0_DFP, 0.0_DFP]), &
          "order 2: jumpDis(2:3) = 0")
  CALL OK(ABS(DOT_PRODUCT(obj%jumpDis, x)) .LT. 1.0E-8_DFP, &
          "order 2: smooth u has no jump of displacement")
  CALL OK(ABS(DOT_PRODUCT(obj%jumpVel, x)) .LT. 1.0E-8_DFP, &
          "order 2: smooth v has no jump of velocity")
  CALL OK(Same1(obj%initialGuess, [0.0_DFP, 1.0_DFP, 0.0_DFP, &
                                   0.0_DFP, 0.0_DFP, 0.0_DFP]), &
          "order 2: initialGuess")
END SUBROUTINE CheckJumpsOrder2

! Test 5: Initiate again with order 1 gives the order 1 sizes
SUBROUTINE Test5()
  CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL CheckSizes(obj, 2_I4B, "order 2 then 1")
  CALL OK(obj%scalingOpt .EQ. "I", &
          "order 2 then 1: scalingOpt kept from last call")
  CALL CheckUpdate(obj, "order 2 then 1")
END SUBROUTINE Test5

! Test 6: the scaling options give the same solution, orders 1 to 3
SUBROUTINE Test6()
  CHARACTER(1) :: label
  INTEGER(I4B) :: order
  REAL(DFP), ALLOCATABLE :: solI(:), solK(:), solM(:)

  DO order = 1, 3
    WRITE (label, "(I1)") order
    CALL Solve(order, "I", solI)
    CALL Solve(order, "K", solK)
    CALL Solve(order, "M", solM)
    CALL OK(Same1(solK, solI), "order "//label//": solution K = I")
    CALL OK(Same1(solM, solI), "order "//label//": solution M = I")
  END DO
END SUBROUTINE Test6

! Test 7: acc(1:3) is exactly zero, orders 1 to 4. The acceleration
! dv/dt at t2 does not depend on un, vn or an, so the coefficients are
! set to zero and carry no round-off.
SUBROUTINE Test7()
  CHARACTER(1) :: label
  INTEGER(I4B) :: order

  DO order = 1, 4
    WRITE (label, "(I1)") order
    CALL GetTimeShapeData(order, elemsd, facetElemsd)
    CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                      scalingOpt="I")
    CALL OK(ALL(obj%acc(1:3) .EQ. 0.0_DFP), &
            "order "//label//": acc(1:3) = 0 exactly")
    CALL OK(ALL(obj%acc_zero(1:3)), "order "//label//": acc_zero(1:3)")
  END DO
END SUBROUTINE Test7

! Solves m a + c v + k u = f(t) for the velocity at the time nodes, with
! the initial values u0, v0 and a different force at each time node
SUBROUTINE Solve(order, scalingOpt, sol)
  INTEGER(I4B), INTENT(IN) :: order
  CHARACTER(1), INTENT(IN) :: scalingOpt
  REAL(DFP), ALLOCATABLE, INTENT(OUT) :: sol(:)

  REAL(DFP), PARAMETER :: m = 2.0_DFP, c = 0.3_DFP, k = 5.0_DFP
  REAL(DFP), PARAMETER :: u0 = 0.4_DFP, v0 = -0.7_DFP
  REAL(DFP), ALLOCATABLE :: mat(:, :), inv(:, :), rhs(:), force(:)
  INTEGER(I4B) :: ii

  CALL GetTimeShapeData(order, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt=scalingOpt)

  ! force integrated with the time shape functions
  force = MATMUL(obj%kt, [(1.0_DFP + 2.0_DFP * ii, ii=1, obj%nrow)])
  rhs = MATMUL(obj%forceCoeff, force) &
        + m * (obj%rhs_m_v1 * v0 + obj%rhs_m_u1 * u0) &
        + c * (obj%rhs_c_v1 * v0 + obj%rhs_c_u1 * u0) &
        + k * (obj%rhs_k_v1 * v0 + obj%rhs_k_u1 * u0)
  mat = m * obj%massMatCoeff + c * obj%dampMatCoeff + k * obj%stiffMatCoeff
  ALLOCATE (inv(obj%nrow, obj%nrow))
  CALL GetInvMat(A=mat, invA=inv)
  sol = MATMUL(inv, rhs)
END SUBROUTINE Solve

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

! Checks that all coefficients are one equation scaled by forceCoeff
SUBROUTINE CheckCoeffs(obj, label)
  TYPE(VStfemAlgorithm2_), INTENT(IN) :: obj
  CHARACTER(*), INTENT(IN) :: label

  REAL(DFP), ALLOCATABLE :: eye(:, :), p(:, :), ktmk(:, :), tn(:)
  INTEGER(I4B) :: nnt, ii

  nnt = obj%nrow
  ALLOCATE (eye(nnt, nnt))
  eye = 0.0_DFP
  DO ii = 1, nnt
    eye(ii, ii) = 1.0_DFP
  END DO
  p = obj%forceCoeff
  tn = facetElemsd%N(1:nnt, 1)
  ktmk = MATMUL(MATMUL(obj%kt, obj%mt_inv), obj%kt)

  CALL OK(Same2(MATMUL(obj%mt, obj%mt_inv), eye), &
          label//": mt * mt_inv = I")
  CALL OK(Same2(obj%massMatCoeff, MATMUL(p, obj%mt)), &
          label//": massMatCoeff = forceCoeff * mt")
  CALL OK(Same2(obj%dampMatCoeff, MATMUL(p, obj%kt)), &
          label//": dampMatCoeff = forceCoeff * kt")
  CALL OK(Same2(obj%stiffMatCoeff, MATMUL(p, ktmk)), &
          label//": stiffMatCoeff = forceCoeff * kt * mt_inv * kt")
  CALL OK(Same1(obj%rhs_m_v1, MATMUL(p, tn)), &
          label//": rhs_m_v1 = forceCoeff * T(t1)")
  CALL OK(Same1(obj%rhs_k_u1, &
                -MATMUL(p, MATMUL(obj%kt, MATMUL(obj%mt_inv, tn)))), &
          label//": rhs_k_u1 = -forceCoeff * kt * mt_inv * T(t1)")
  CALL OK(ALL(ABS(obj%rhs_m_u1) .LT. tol), label//": rhs_m_u1 = 0")
  CALL OK(ALL(ABS(obj%rhs_c_u1) .LT. tol), label//": rhs_c_u1 = 0")
  CALL OK(ALL(ABS(obj%rhs_c_v1) .LT. tol), label//": rhs_c_v1 = 0")
  CALL OK(ALL(ABS(obj%rhs_k_v1) .LT. tol), label//": rhs_k_v1 = 0")
END SUBROUTINE CheckCoeffs

! Checks the update coefficients of an order 1 element
SUBROUTINE CheckUpdate(obj, label)
  TYPE(VStfemAlgorithm2_), INTENT(IN) :: obj
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(Same1(obj%vel, [0.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP]), &
          label//": vel")
  CALL OK(Same1(obj%dis, [1.0_DFP, 0.0_DFP, 0.0_DFP, h / 2.0_DFP, &
                          h / 2.0_DFP]), label//": dis")
  CALL OK(Same1(obj%acc, [0.0_DFP, 0.0_DFP, 0.0_DFP, -1.0_DFP / h, &
                          1.0_DFP / h]), label//": acc")
  CALL OK(Same1(obj%jumpVel, [0.0_DFP, -1.0_DFP, 0.0_DFP, 1.0_DFP, &
                              0.0_DFP]), label//": jumpVel")
  CALL OK(Same1(obj%jumpDis, [0.0_DFP, 0.0_DFP, 0.0_DFP, h / 6.0_DFP, &
                              -h / 6.0_DFP]), label//": jumpDis")
  CALL OK(Same1(obj%initialGuess, [0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                                   0.0_DFP]), label//": initialGuess")
END SUBROUTINE CheckUpdate

! Checks the sizes of the coefficient arrays for nnt time nodes
SUBROUTINE CheckSizes(obj, nnt, label)
  TYPE(VStfemAlgorithm2_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: nnt
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(SIZE(obj%dis) .EQ. nnt + 3, label//": SIZE(dis)")
  CALL OK(SIZE(obj%vel) .EQ. nnt + 3, label//": SIZE(vel)")
  CALL OK(SIZE(obj%acc) .EQ. nnt + 3, label//": SIZE(acc)")
  CALL OK(SIZE(obj%dis_zero) .EQ. nnt + 3, label//": SIZE(dis_zero)")
  CALL OK(SIZE(obj%rhs_m_v1) .EQ. nnt, label//": SIZE(rhs_m_v1)")
  CALL OK(SIZE(obj%rhs_k_u1) .EQ. nnt, label//": SIZE(rhs_k_u1)")
  CALL OK(ALL(SHAPE(obj%mt) .EQ. [nnt, nnt]), label//": SHAPE(mt)")
  CALL OK(ALL(SHAPE(obj%kt) .EQ. [nnt, nnt]), label//": SHAPE(kt)")
  CALL OK(ALL(SHAPE(obj%stiffMatCoeff) .EQ. [nnt, nnt]), &
          label//": SHAPE(stiffMatCoeff)")
END SUBROUTINE CheckSizes

! Checks that the zero flags agree with the coefficients
SUBROUTINE CheckFlags(obj, label)
  TYPE(VStfemAlgorithm2_), INTENT(IN) :: obj
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(Agree(obj%dis, obj%dis_zero), label//": dis_zero")
  CALL OK(Agree(obj%vel, obj%vel_zero), label//": vel_zero")
  CALL OK(Agree(obj%jumpDis, obj%jumpDis_zero), label//": jumpDis_zero")
  CALL OK(Agree(obj%jumpVel, obj%jumpVel_zero), label//": jumpVel_zero")
  CALL OK(Agree(obj%initialGuess, obj%initialGuess_zero), &
          label//": initialGuess_zero")
  CALL OK(Agree(obj%rhs_m_v1, obj%rhs_m_v1_zero), label//": rhs_m_v1_zero")
  CALL OK(Agree(obj%rhs_k_u1, obj%rhs_k_u1_zero), label//": rhs_k_u1_zero")
  CALL OK(Agree(obj%rhs_m_u1, obj%rhs_m_u1_zero), label//": rhs_m_u1_zero")
END SUBROUTINE CheckFlags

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
