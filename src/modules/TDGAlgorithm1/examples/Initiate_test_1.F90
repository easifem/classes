!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Initiate of TDGAlgorithm1_
!
! Initiate takes the shape data of a time element and its facets. The
! test builds them from a Lagrange element in time on [t1, t2] with
! h = t2 - t1 = 0.5.
!
! For order 1, with T1 = 1 at t1 and T2 = 1 at t2:
!
!- kt = h/6 [2, 1; 1, 2]
!- mt(i, j) = int T_i dT_j/dt + T_i(t1) T_j(t1) = [1/2, 1/2; -1/2, 1/2]
!- dis(3:4) = [0, 1], vel(3:4) = [-1/h, 1/h], rhs_m_u1 = [1, 0]
!- initialGuess = [1, 0, 0, 0]: every nodal value starts at u0
!
! For order 2 the test checks properties that hold for any order:
! the entries of kt sum to h, mt + mt^T = N(t1) N(t1)^T + N(t2) N(t2)^T,
! the row sums of mt are rhs_m_u1, the entries of dis(3:) sum to 1 and
! the entries of vel(3:) sum to 0.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE TDGAlgorithm1_Class, ONLY: TDGAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [1.0_DFP, 1.5_DFP]
REAL(DFP), PARAMETER :: h = 0.5_DFP
TYPE(TDGAlgorithm1_) :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd

CALL e%SetQuietMode(math%yes)

! Test 1: order 1, sizes and exact values
CALL Test1()

! Test 2: order 2, sizes and properties
CALL Test2()

! Test 3: Initiate again with order 1 gives the order 1 sizes
CALL Test3()

CALL obj%DEALLOCATE()

CONTAINS

! Test 1: order 1, sizes and exact values
SUBROUTINE Test1()
  CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)
  CALL OK(.NOT. obj%IsInitiated(), "order 1: not initiated before")
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL OK(obj%IsInitiated(), "order 1: initiated")
  CALL OK(obj%name .EQ. "TDG1", "order 1: name")
  CALL OK(obj%nrow .EQ. 2, "order 1: nrow = 2")
  CALL OK(obj%ncol .EQ. 2, "order 1: ncol = 2")
  CALL CheckSizes(obj, 2_I4B, "order 1")

  CALL OK(Same2(obj%kt, h / 6.0_DFP * &
                RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2])), &
          "order 1: kt")
  ! RESHAPE fills by columns: mt = [1/2, 1/2; -1/2, 1/2]
  CALL OK(Same2(obj%mt, RESHAPE([0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP], &
                                [2, 2])), "order 1: mt")
  CALL OK(Same1(obj%dis, [0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP]), &
          "order 1: dis")
  CALL OK(Same1(obj%vel, [0.0_DFP, 0.0_DFP, -1.0_DFP / h, 1.0_DFP / h]), &
          "order 1: vel")
  CALL OK(Same1(obj%rhs_m_u1, [1.0_DFP, 0.0_DFP]), "order 1: rhs_m_u1")
  CALL OK(ALL(ABS(obj%rhs_m_v1) .LT. tol), "order 1: rhs_m_v1 = 0")
  CALL OK(ALL(ABS(obj%rhs_k_u1) .LT. tol), "order 1: rhs_k_u1 = 0")
  CALL OK(ALL(ABS(obj%rhs_k_v1) .LT. tol), "order 1: rhs_k_v1 = 0")
  CALL OK(Same1(obj%initialGuess, [1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP]), &
          "order 1: initialGuess = [1, 0, 0, 0]")
  CALL CheckFlags(obj, "order 1")
END SUBROUTINE Test1

! Test 2: order 2, sizes and properties
SUBROUTINE Test2()
  REAL(DFP) :: n1(3), n2(3), jump(3, 3)
  INTEGER(I4B) :: i, j

  CALL GetTimeShapeData(2_I4B, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL OK(obj%nrow .EQ. 3, "order 2: nrow = 3")
  CALL OK(obj%ncol .EQ. 3, "order 2: ncol = 3")
  CALL CheckSizes(obj, 3_I4B, "order 2")

  n1 = facetElemsd%N(1:3, 1)
  n2 = facetElemsd%N(1:3, 2)
  DO j = 1, 3
    DO i = 1, 3
      jump(i, j) = n1(i) * n1(j) + n2(i) * n2(j)
    END DO
  END DO

  CALL OK(ABS(SUM(obj%kt) - h) .LT. tol, "order 2: SUM(kt) = h")
  CALL OK(Same2(obj%mt + TRANSPOSE(obj%mt), jump), &
          "order 2: mt + mt^T = N(t1) N(t1)^T + N(t2) N(t2)^T")
  CALL OK(Same1(SUM(obj%mt, dim=2), obj%rhs_m_u1), &
          "order 2: row sums of mt = rhs_m_u1")
  CALL OK(Same1(obj%rhs_m_u1, n1), "order 2: rhs_m_u1 = N(t1)")
  CALL OK(ABS(SUM(obj%dis(3:5)) - 1.0_DFP) .LT. tol, &
          "order 2: SUM(dis(3:)) = 1")
  CALL OK(ABS(SUM(obj%vel(3:5))) .LT. tol, "order 2: SUM(vel(3:)) = 0")
  CALL CheckFlags(obj, "order 2")
END SUBROUTINE Test2

! Test 3: Initiate again with order 1 gives the order 1 sizes
SUBROUTINE Test3()
  CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL CheckSizes(obj, 2_I4B, "order 2 then 1")
  CALL OK(Same1(obj%rhs_m_u1, [1.0_DFP, 0.0_DFP]), &
          "order 2 then 1: rhs_m_u1")
END SUBROUTINE Test3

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

! Checks the sizes of all coefficient arrays for nnt time nodes
SUBROUTINE CheckSizes(obj, nnt, label)
  TYPE(TDGAlgorithm1_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: nnt
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(SIZE(obj%dis) .EQ. nnt + 2, label//": SIZE(dis)")
  CALL OK(SIZE(obj%vel) .EQ. nnt + 2, label//": SIZE(vel)")
  CALL OK(SIZE(obj%initialGuess) .EQ. nnt + 2, label//": SIZE(initialGuess)")
  CALL OK(SIZE(obj%dis_zero) .EQ. nnt + 2, label//": SIZE(dis_zero)")
  CALL OK(SIZE(obj%vel_zero) .EQ. nnt + 2, label//": SIZE(vel_zero)")
  CALL OK(SIZE(obj%initialGuess_zero) .EQ. nnt + 2, &
          label//": SIZE(initialGuess_zero)")
  CALL OK(SIZE(obj%rhs_m_u1) .EQ. nnt, label//": SIZE(rhs_m_u1)")
  CALL OK(SIZE(obj%rhs_m_v1) .EQ. nnt, label//": SIZE(rhs_m_v1)")
  CALL OK(SIZE(obj%rhs_k_u1) .EQ. nnt, label//": SIZE(rhs_k_u1)")
  CALL OK(SIZE(obj%rhs_k_v1) .EQ. nnt, label//": SIZE(rhs_k_v1)")
  CALL OK(SIZE(obj%rhs_m_u1_zero) .EQ. nnt, label//": SIZE(rhs_m_u1_zero)")
  CALL OK(SIZE(obj%rhs_m_v1_zero) .EQ. nnt, label//": SIZE(rhs_m_v1_zero)")
  CALL OK(SIZE(obj%rhs_k_u1_zero) .EQ. nnt, label//": SIZE(rhs_k_u1_zero)")
  CALL OK(SIZE(obj%rhs_k_v1_zero) .EQ. nnt, label//": SIZE(rhs_k_v1_zero)")
  CALL OK(ALL(SHAPE(obj%mt) .EQ. [nnt, nnt]), label//": SHAPE(mt)")
  CALL OK(ALL(SHAPE(obj%kt) .EQ. [nnt, nnt]), label//": SHAPE(kt)")
END SUBROUTINE CheckSizes

! Checks that the zero flags agree with the coefficients
SUBROUTINE CheckFlags(obj, label)
  TYPE(TDGAlgorithm1_), INTENT(IN) :: obj
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(Agree(obj%dis, obj%dis_zero), label//": dis_zero")
  CALL OK(Agree(obj%vel, obj%vel_zero), label//": vel_zero")
  CALL OK(Agree(obj%initialGuess, obj%initialGuess_zero), &
          label//": initialGuess_zero")
  CALL OK(Agree(obj%rhs_m_u1, obj%rhs_m_u1_zero), label//": rhs_m_u1_zero")
  CALL OK(Agree(obj%rhs_m_v1, obj%rhs_m_v1_zero), label//": rhs_m_v1_zero")
  CALL OK(Agree(obj%rhs_k_u1, obj%rhs_k_u1_zero), label//": rhs_k_u1_zero")
  CALL OK(Agree(obj%rhs_k_v1, obj%rhs_k_v1_zero), label//": rhs_k_v1_zero")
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
