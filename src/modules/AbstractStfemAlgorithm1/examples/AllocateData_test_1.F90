!> author: Shion Shimizu
! date: 2026-12-25
! summary: AllocateData sizes the coefficient arrays for nnt time nodes
!
! The vectors initialGuess, jumpDis, dis and vel have nnt + 2 entries,
! for [u0, v0, sol]. The other vectors have nnt entries and the
! matrices are nnt by nnt. A second call resizes the arrays.
! AllocateData does not set nrow, ncol, nips or isInit.

PROGRAM main
USE AbstractStfemAlgorithm1_Class, ONLY: AbstractStfemAlgorithm1_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(AbstractStfemAlgorithm1_) :: obj
INTEGER(I4B), PARAMETER :: nnt = 3

CALL e%SetQuietMode(math%yes)

CALL obj%AllocateData(nnt=nnt)

! Test 1: rhs and nodal vectors have nnt entries
BLOCK
  CALL OK(SIZE(obj%rhs_m_u1) .EQ. nnt, "size of rhs_m_u1 is nnt")
  CALL OK(SIZE(obj%rhs_k_u1) .EQ. nnt, "size of rhs_k_u1 is nnt")
  CALL OK(SIZE(obj%rhs_m_u1_zero) .EQ. nnt, &
          "size of rhs_m_u1_zero is nnt")
  CALL OK(SIZE(obj%rhs_k_u1_zero) .EQ. nnt, &
          "size of rhs_k_u1_zero is nnt")
  CALL OK(SIZE(obj%stvel_u0) .EQ. nnt, "size of stvel_u0 is nnt")
  CALL OK(SIZE(obj%stdisp_u0) .EQ. nnt, "size of stdisp_u0 is nnt")
END BLOCK

! Test 2: update vectors have nnt + 2 entries
BLOCK
  CALL OK(SIZE(obj%initialGuess) .EQ. nnt + 2, &
          "size of initialGuess is nnt+2")
  CALL OK(SIZE(obj%jumpDis) .EQ. nnt + 2, "size of jumpDis is nnt+2")
  CALL OK(SIZE(obj%dis) .EQ. nnt + 2, "size of dis is nnt+2")
  CALL OK(SIZE(obj%vel) .EQ. nnt + 2, "size of vel is nnt+2")
  CALL OK(SIZE(obj%initialGuess_zero) .EQ. nnt + 2, &
          "size of initialGuess_zero is nnt+2")
  CALL OK(SIZE(obj%jumpDis_zero) .EQ. nnt + 2, &
          "size of jumpDis_zero is nnt+2")
  CALL OK(SIZE(obj%dis_zero) .EQ. nnt + 2, "size of dis_zero is nnt+2")
  CALL OK(SIZE(obj%vel_zero) .EQ. nnt + 2, "size of vel_zero is nnt+2")
END BLOCK

! Test 3: matrices are nnt by nnt
BLOCK
  CALL OK(ALL(SHAPE(obj%massMatCoeff) .EQ. [nnt, nnt]), &
          "shape of massMatCoeff is (nnt, nnt)")
  CALL OK(ALL(SHAPE(obj%stiffMatCoeff) .EQ. [nnt, nnt]), &
          "shape of stiffMatCoeff is (nnt, nnt)")
  CALL OK(ALL(SHAPE(obj%forceCoeff) .EQ. [nnt, nnt]), &
          "shape of forceCoeff is (nnt, nnt)")
  CALL OK(ALL(SHAPE(obj%stvel_sol) .EQ. [nnt, nnt]), &
          "shape of stvel_sol is (nnt, nnt)")
  CALL OK(ALL(SHAPE(obj%stdisp_sol) .EQ. [nnt, nnt]), &
          "shape of stdisp_sol is (nnt, nnt)")
  CALL OK(ALL(SHAPE(obj%kt) .EQ. [nnt, nnt]), "shape of kt is (nnt, nnt)")
  CALL OK(ALL(SHAPE(obj%mt) .EQ. [nnt, nnt]), "shape of mt is (nnt, nnt)")
  CALL OK(ALL(SHAPE(obj%kt_inv) .EQ. [nnt, nnt]), &
          "shape of kt_inv is (nnt, nnt)")
  CALL OK(ALL(SHAPE(obj%mt_inv) .EQ. [nnt, nnt]), &
          "shape of mt_inv is (nnt, nnt)")
END BLOCK

! Test 4: the new arrays are zero (real) and false (logical)
BLOCK
  CALL OK(ALL(obj%dis .EQ. 0.0_DFP), "dis is zero")
  CALL OK(ALL(obj%stiffMatCoeff .EQ. 0.0_DFP), "stiffMatCoeff is zero")
  CALL OK(.NOT. ANY(obj%dis_zero), "dis_zero is false")
END BLOCK

! Test 5: a second call with another nnt resizes the arrays
BLOCK
  obj%dis = 1.0_DFP
  CALL obj%AllocateData(nnt=2)
  CALL OK(SIZE(obj%rhs_m_u1) .EQ. 2, "rhs_m_u1 resized to 2")
  CALL OK(SIZE(obj%dis) .EQ. 4, "dis resized to 4")
  CALL OK(ALL(obj%dis .EQ. 0.0_DFP), "resized dis is zero")
  CALL OK(ALL(SHAPE(obj%mt) .EQ. [2, 2]), "mt resized to (2, 2)")
END BLOCK

! Test 6: AllocateData does not set nrow, ncol, nips or isInit
BLOCK
  CALL OK(obj%nrow .EQ. 0, "nrow stays 0")
  CALL OK(obj%ncol .EQ. 0, "ncol stays 0")
  CALL OK(obj%nips .EQ. 0, "nips stays 0")
  CALL OK(.NOT. obj%IsInitiated(), "isInit stays false")
  CALL OK(.NOT. ALLOCATED(obj%disQP), "disQP is not allocated")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
