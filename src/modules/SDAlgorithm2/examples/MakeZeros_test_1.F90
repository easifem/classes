!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: MakeZeros of SDAlgorithm2_
!
! MakeZeros sets each zero flag to true where the matching coefficient
! is zero. Initiate calls it, so after Initiate the flags agree with the
! coefficients.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SDAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: flags follow coefficients set by hand
BLOCK
  CALL obj%NewmarkBetaMethod()
  obj%tanmat = [1.0_DFP, 0.0_DFP, 2.0_DFP]
  obj%rhs_f1 = 0.0_DFP
  obj%rhs_f2 = 1.0_DFP
  CALL obj%MakeZeros()
  CALL OK(ALL(obj%tanmat_zero .EQV. [.FALSE., .TRUE., .FALSE.]), &
          "tanmat_zero = [F, T, F]")
  CALL OK(obj%rhs_f1_zero, "rhs_f1_zero is true")
  CALL OK(.NOT. obj%rhs_f2_zero, "rhs_f2_zero is false")
END BLOCK

! Test 2: after Initiate the flags agree with the coefficients
BLOCK
  CALL obj%HHTAlphaMethod(alpha=-0.1_DFP, form="A")
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(Agree(obj%tanmat, obj%tanmat_zero), "tanmat flags")
  CALL OK(Agree(obj%rhs_u1, obj%rhs_u1_zero), "rhs_u1 flags")
  CALL OK(Agree(obj%rhs_v1, obj%rhs_v1_zero), "rhs_v1 flags")
  CALL OK(Agree(obj%rhs_a1, obj%rhs_a1_zero), "rhs_a1 flags")
  CALL OK(Agree(obj%dis, obj%dis_zero), "dis flags")
  CALL OK(Agree(obj%vel, obj%vel_zero), "vel flags")
  CALL OK(Agree(obj%acc, obj%acc_zero), "acc flags")
  CALL OK(Agree(obj%initialGuess, obj%initialGuess_zero), &
          "initialGuess flags")
END BLOCK

CONTAINS

! True if flag is set exactly where a is zero
FUNCTION Agree(a, flag) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  LOGICAL(LGT), INTENT(IN) :: flag(:)
  LOGICAL(LGT) :: ans

  ans = ALL(flag .EQV. (ABS(a) .LT. tol))
END FUNCTION Agree

END PROGRAM main
