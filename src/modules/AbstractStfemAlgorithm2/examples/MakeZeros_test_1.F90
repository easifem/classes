!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: MakeZeros marks the zero entries of the coefficient vectors

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(AbstractStfemAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%AllocateData(nnt=2)

! Test 1: all coefficients are zero after AllocateData
BLOCK
  CALL obj%MakeZeros()
  CALL OK(ALL(obj%rhs_m_u1_zero), "rhs_m_u1_zero all true")
  CALL OK(ALL(obj%rhs_k_v1_zero), "rhs_k_v1_zero all true")
  CALL OK(ALL(obj%initialGuess_zero), "initialGuess_zero all true")
  CALL OK(ALL(obj%acc_zero), "acc_zero all true")
END BLOCK

! Test 2: nonzero entries give false flags
BLOCK
  obj%rhs_m_u1 = [0.0_DFP, 1.0_DFP]
  obj%rhs_c_v1 = [2.0_DFP, 0.0_DFP]
  obj%dis = [1.0_DFP, 0.0_DFP, 0.5_DFP, 0.0_DFP, -1.0_DFP]
  obj%jumpVel = [0.0_DFP, 0.0_DFP, 0.0_DFP, 3.0_DFP, 0.0_DFP]
  CALL obj%MakeZeros()
  CALL OK(ALL(obj%rhs_m_u1_zero .EQV. [.TRUE., .FALSE.]), &
          "rhs_m_u1_zero matches rhs_m_u1")
  CALL OK(ALL(obj%rhs_c_v1_zero .EQV. [.FALSE., .TRUE.]), &
          "rhs_c_v1_zero matches rhs_c_v1")
  CALL OK(ALL(obj%dis_zero .EQV. &
              [.FALSE., .TRUE., .FALSE., .TRUE., .FALSE.]), &
          "dis_zero matches dis")
  CALL OK(ALL(obj%jumpVel_zero .EQV. &
              [.TRUE., .TRUE., .TRUE., .FALSE., .TRUE.]), &
          "jumpVel_zero matches jumpVel")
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
