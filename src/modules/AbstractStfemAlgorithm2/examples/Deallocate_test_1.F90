!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate frees the arrays and resets the scalar components

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(AbstractStfemAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%AllocateData(nnt=3)
obj%scalingOpt = "K"
obj%isInit = math%yes
obj%nrow = 3
obj%ncol = 3

CALL obj%DEALLOCATE()

! Test 1: scalar components get their default values
BLOCK
  CALL OK(obj%scalingOpt .EQ. "M", "scalingOpt reset to M")
  CALL OK(.NOT. obj%isInit, "isInit reset to false")
  CALL OK(obj%nrow .EQ. 0, "nrow reset to 0")
  CALL OK(obj%ncol .EQ. 0, "ncol reset to 0")
END BLOCK

! Test 2: coefficient vectors and their flags are deallocated
BLOCK
  CALL OK(.NOT. ALLOCATED(obj%rhs_m_u1), "rhs_m_u1 deallocated")
  CALL OK(.NOT. ALLOCATED(obj%rhs_k_v1_zero), &
          "rhs_k_v1_zero deallocated")
  CALL OK(.NOT. ALLOCATED(obj%initialGuess), "initialGuess deallocated")
  CALL OK(.NOT. ALLOCATED(obj%acc_zero), "acc_zero deallocated")
  CALL OK(.NOT. ALLOCATED(obj%kt_inv_tn), "kt_inv_tn deallocated")
  CALL OK(.NOT. ALLOCATED(obj%stvel_u0), "stvel_u0 deallocated")
  CALL OK(.NOT. ALLOCATED(obj%stdisp_u0), "stdisp_u0 deallocated")
END BLOCK

! Test 3: coefficient matrices are deallocated
BLOCK
  CALL OK(.NOT. ALLOCATED(obj%massMatCoeff), "massMatCoeff deallocated")
  CALL OK(.NOT. ALLOCATED(obj%forceCoeff), "forceCoeff deallocated")
  CALL OK(.NOT. ALLOCATED(obj%kt), "kt deallocated")
  CALL OK(.NOT. ALLOCATED(obj%mt_inv_kt), "mt_inv_kt deallocated")
  CALL OK(.NOT. ALLOCATED(obj%kt_mt_inv), "kt_mt_inv deallocated")
  CALL OK(.NOT. ALLOCATED(obj%mt_kt_inv), "mt_kt_inv deallocated")
  CALL OK(.NOT. ALLOCATED(obj%stvel_sol), "stvel_sol deallocated")
  CALL OK(.NOT. ALLOCATED(obj%stdisp_sol), "stdisp_sol deallocated")
END BLOCK

! Test 4: Deallocate on an empty object does nothing harmful
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. ALLOCATED(obj%dis), "second Deallocate is safe")
END BLOCK

END PROGRAM main
