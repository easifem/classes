!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: AllocateData sizes the coefficient arrays for nnt time nodes

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(AbstractStfemAlgorithm2_) :: obj
INTEGER(I4B), PARAMETER :: nnt = 3

CALL e%SetQuietMode(math%yes)

CALL obj%AllocateData(nnt=nnt)

! Test 1: rhs vectors have nnt entries
BLOCK
  CALL OK(SIZE(obj%rhs_m_u1) .EQ. nnt, "size of rhs_m_u1 is nnt")
  CALL OK(SIZE(obj%rhs_k_v1) .EQ. nnt, "size of rhs_k_v1 is nnt")
  CALL OK(SIZE(obj%rhs_c_u1_zero) .EQ. nnt, &
          "size of rhs_c_u1_zero is nnt")
  CALL OK(SIZE(obj%stvel_u0) .EQ. nnt, "size of stvel_u0 is nnt")
  CALL OK(SIZE(obj%stdisp_u0) .EQ. nnt, "size of stdisp_u0 is nnt")
END BLOCK

! Test 2: update vectors have nnt + 3 entries
BLOCK
  CALL OK(SIZE(obj%initialGuess) .EQ. nnt + 3, &
          "size of initialGuess is nnt+3")
  CALL OK(SIZE(obj%jumpDis) .EQ. nnt + 3, "size of jumpDis is nnt+3")
  CALL OK(SIZE(obj%jumpVel) .EQ. nnt + 3, "size of jumpVel is nnt+3")
  CALL OK(SIZE(obj%dis) .EQ. nnt + 3, "size of dis is nnt+3")
  CALL OK(SIZE(obj%vel) .EQ. nnt + 3, "size of vel is nnt+3")
  CALL OK(SIZE(obj%acc) .EQ. nnt + 3, "size of acc is nnt+3")
  CALL OK(SIZE(obj%acc_zero) .EQ. nnt + 3, "size of acc_zero is nnt+3")
END BLOCK

! Test 3: matrices are nnt by nnt
BLOCK
  CALL OK(ALL(SHAPE(obj%massMatCoeff) .EQ. [nnt, nnt]), &
          "shape of massMatCoeff is (nnt, nnt)")
  CALL OK(ALL(SHAPE(obj%forceCoeff) .EQ. [nnt, nnt]), &
          "shape of forceCoeff is (nnt, nnt)")
  CALL OK(ALL(SHAPE(obj%kt) .EQ. [nnt, nnt]), "shape of kt is (nnt, nnt)")
  CALL OK(ALL(SHAPE(obj%mt_kt_inv) .EQ. [nnt, nnt]), &
          "shape of mt_kt_inv is (nnt, nnt)")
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
  CALL OK(SIZE(obj%dis) .EQ. 5, "dis resized to 5")
  CALL OK(ALL(obj%dis .EQ. 0.0_DFP), "resized dis is zero")
  CALL OK(ALL(SHAPE(obj%mt) .EQ. [2, 2]), "mt resized to (2, 2)")
END BLOCK

! Test 6: AllocateData does not set nrow, ncol or isInit
BLOCK
  CALL OK(obj%nrow .EQ. 0, "nrow stays 0")
  CALL OK(obj%ncol .EQ. 0, "ncol stays 0")
  CALL OK(.NOT. obj%isInit, "isInit stays false")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
