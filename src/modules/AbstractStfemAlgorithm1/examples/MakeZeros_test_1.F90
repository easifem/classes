!> author: Shion Shimizu
! date: 2026-12-25
! summary: MakeZeros marks the zero entries of the coefficient vectors

PROGRAM main
USE AbstractStfemAlgorithm1_Class, ONLY: AbstractStfemAlgorithm1_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(AbstractStfemAlgorithm1_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%AllocateData(nnt=2)

! Test 1: all coefficients are zero after AllocateData
BLOCK
  CALL obj%MakeZeros()
  CALL OK(ALL(obj%rhs_m_u1_zero), "rhs_m_u1_zero all true")
  CALL OK(ALL(obj%rhs_k_u1_zero), "rhs_k_u1_zero all true")
  CALL OK(ALL(obj%initialGuess_zero), "initialGuess_zero all true")
  CALL OK(ALL(obj%jumpDis_zero), "jumpDis_zero all true")
  CALL OK(ALL(obj%dis_zero), "dis_zero all true")
  CALL OK(ALL(obj%vel_zero), "vel_zero all true")
END BLOCK

! Test 2: nonzero entries give false flags
BLOCK
  obj%rhs_m_u1 = [0.0_DFP, 1.0_DFP]
  obj%rhs_k_u1 = [2.0_DFP, 0.0_DFP]
  obj%dis = [1.0_DFP, 0.0_DFP, 0.5_DFP, 0.0_DFP]
  obj%jumpDis = [0.0_DFP, 0.0_DFP, 3.0_DFP, 0.0_DFP]
  obj%initialGuess = [0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP]
  CALL obj%MakeZeros()
  CALL OK(ALL(obj%rhs_m_u1_zero .EQV. [.TRUE., .FALSE.]), &
          "rhs_m_u1_zero matches rhs_m_u1")
  CALL OK(ALL(obj%rhs_k_u1_zero .EQV. [.FALSE., .TRUE.]), &
          "rhs_k_u1_zero matches rhs_k_u1")
  CALL OK(ALL(obj%dis_zero .EQV. [.FALSE., .TRUE., .FALSE., .TRUE.]), &
          "dis_zero matches dis")
  CALL OK(ALL(obj%jumpDis_zero .EQV. [.TRUE., .TRUE., .FALSE., .TRUE.]), &
          "jumpDis_zero matches jumpDis")
  CALL OK(ALL(obj%initialGuess_zero .EQV. &
              [.TRUE., .FALSE., .TRUE., .TRUE.]), &
          "initialGuess_zero matches initialGuess")
  CALL OK(ALL(obj%vel_zero), "vel_zero stays all true")
END BLOCK

! Test 3: values within the approxeq tolerance count as zero
BLOCK
  obj%vel = 0.0_DFP
  obj%vel(1) = 1.0E-20_DFP
  CALL obj%MakeZeros()
  CALL OK(obj%vel_zero(1), "tiny value counts as zero")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
