!> author: Shion Shimizu
! date: 2026-12-25
! summary: Coefficients of UStfemAlgorithm1_ for a linear time element
!
! The test uses a linear Lagrange element in time on [1, 1.5], so
! h = 0.5, b = T(tn+) = [1, 0] and e = T(tn+1) = [0, 1]. With
!
!- kt = [1/6, 1/12; 1/12, 1/6], kt_inv = [8, -4; -4, 8]
!- mt = [1/2, 1/2; -1/2, 1/2], mt_inv = [1, -1; 1, 1]
!
! the U form `S (mt x M + kt x K) U = S F_st + S b x (M u0)` gives,
! for each scaling (matrices written row by row):
!
!- "I": S = I, mass = mt, stiff = kt, rhs_m_u1 = [1, 0]
!- "M": S = mt_inv, mass = I, stiff = [1/12, -1/12; 1/4, 1/4],
!  rhs_m_u1 = [1, 1]
!- "K": S = kt_inv, mass = [6, 2; -6, 2], stiff = I, rhs_m_u1 = [8, -4]
!
! rhs_k_u1 is zero. The update coefficients do not depend on the
! scaling: dis = [0, 0, 0, 1], vel = [4, 0, -6, 2],
! jumpDis = [-1, 0, 1, 0], initialGuess = [1, 0, 0, 0],
! stdisp_sol = I, stdisp_u0 = 0, stvel_sol = [6, 2; -6, 2] and
! stvel_u0 = [-8, 4].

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
USE UStfemAlgorithm1_Class, ONLY: UStfemAlgorithm1_
IMPLICIT NONE

REAL(DFP), PARAMETER :: times(2) = [1.0_DFP, 1.5_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: one = 1.0_DFP, zero = 0.0_DFP
TYPE(UStfemAlgorithm1_) :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd
REAL(DFP) :: eye(2, 2), kt(2, 2), kt_inv(2, 2), mt(2, 2), mt_inv(2, 2)

CALL e%SetQuietMode(math%yes)
CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)

eye = Mat(one, zero, zero, one)
kt = Mat(one / 6.0_DFP, one / 12.0_DFP, one / 12.0_DFP, one / 6.0_DFP)
kt_inv = Mat(8.0_DFP, -4.0_DFP, -4.0_DFP, 8.0_DFP)
mt = Mat(0.5_DFP, 0.5_DFP, -0.5_DFP, 0.5_DFP)
mt_inv = Mat(one, -one, one, one)

! Test 1: scaling "I"
BLOCK
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="I")
  CALL OK(obj%IsInitiated(), "I: initiated")
  CALL OK(Near2(obj%forceCoeff, eye), "I: forceCoeff")
  CALL OK(Near2(obj%massMatCoeff, mt), "I: massMatCoeff")
  CALL OK(Near2(obj%stiffMatCoeff, kt), "I: stiffMatCoeff")
  CALL OK(Near1(obj%rhs_m_u1, [one, zero]), "I: rhs_m_u1")
  CALL OK(Near1(obj%rhs_k_u1, [zero, zero]), "I: rhs_k_u1")
  CALL CheckUpdate("I")
END BLOCK

! Test 2: scaling "M", the default
BLOCK
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="M")
  CALL OK(Near2(obj%forceCoeff, mt_inv), "M: forceCoeff")
  CALL OK(ALL(obj%massMatCoeff .EQ. eye), "M: massMatCoeff is exactly I")
  CALL OK(Near2(obj%stiffMatCoeff, Mat(one / 12.0_DFP, -one / 12.0_DFP, &
                                       0.25_DFP, 0.25_DFP)), &
          "M: stiffMatCoeff")
  CALL OK(Near1(obj%rhs_m_u1, [one, one]), "M: rhs_m_u1")
  CALL OK(Near1(obj%rhs_k_u1, [zero, zero]), "M: rhs_k_u1")
  CALL CheckUpdate("M")
END BLOCK

! Test 3: scaling "K"
BLOCK
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                    scalingOpt="K")
  CALL OK(Near2(obj%forceCoeff, kt_inv), "K: forceCoeff")
  CALL OK(Near2(obj%massMatCoeff, Mat(6.0_DFP, 2.0_DFP, -6.0_DFP, &
                                      2.0_DFP)), "K: massMatCoeff")
  CALL OK(ALL(obj%stiffMatCoeff .EQ. eye), &
          "K: stiffMatCoeff is exactly I")
  CALL OK(Near1(obj%rhs_m_u1, [8.0_DFP, -4.0_DFP]), "K: rhs_m_u1")
  CALL OK(Near1(obj%rhs_k_u1, [zero, zero]), "K: rhs_k_u1")
  CALL CheckUpdate("K")
END BLOCK

! Test 4: without scalingOpt the current option is kept
BLOCK
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL OK(obj%scalingOpt .EQ. "K", "no scalingOpt: K is kept")
  CALL obj%DEALLOCATE()
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL OK(obj%scalingOpt .EQ. "M", "new object: default M")
  CALL OK(ALL(obj%massMatCoeff .EQ. eye), "new object: M scaling")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Checks the coefficients that do not depend on the scaling
SUBROUTINE CheckUpdate(opt)
  CHARACTER(*), INTENT(IN) :: opt

  CALL OK(Near1(obj%dis, [zero, zero, zero, one]), opt//": dis")
  CALL OK(Near1(obj%vel, [4.0_DFP, zero, -6.0_DFP, 2.0_DFP]), &
          opt//": vel")
  CALL OK(Near1(obj%jumpDis, [-one, zero, one, zero]), opt//": jumpDis")
  CALL OK(Near1(obj%initialGuess, [one, zero, zero, zero]), &
          opt//": initialGuess")
  CALL OK(Near2(obj%stdisp_sol, eye), opt//": stdisp_sol")
  CALL OK(Near1(obj%stdisp_u0, [zero, zero]), opt//": stdisp_u0")
  CALL OK(Near2(obj%stvel_sol, Mat(6.0_DFP, 2.0_DFP, -6.0_DFP, &
                                   2.0_DFP)), opt//": stvel_sol")
  CALL OK(Near1(obj%stvel_u0, [-8.0_DFP, 4.0_DFP]), opt//": stvel_u0")

  ! zero flags
  CALL OK(ALL(obj%dis_zero .EQV. [.TRUE., .TRUE., .TRUE., .FALSE.]), &
          opt//": dis_zero")
  CALL OK(ALL(obj%vel_zero .EQV. [.FALSE., .TRUE., .FALSE., .FALSE.]), &
          opt//": vel_zero")
  CALL OK(ALL(obj%rhs_k_u1_zero), opt//": rhs_k_u1_zero")
END SUBROUTINE CheckUpdate

! 2 by 2 matrix from its entries, row by row
FUNCTION Mat(a11, a12, a21, a22) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a11, a12, a21, a22
  REAL(DFP) :: ans(2, 2)

  ans(1, :) = [a11, a12]
  ans(2, :) = [a21, a22]
END FUNCTION Mat

! True if a and b agree within tol
FUNCTION Near1(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION Near1

! True if a and b agree within tol
FUNCTION Near2(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:, :), b(:, :)
  LOGICAL(LGT) :: ans

  ans = ALL(SHAPE(a) .EQ. SHAPE(b))
  IF (ans) ans = ALL(ABS(a - b) .LT. tol)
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
