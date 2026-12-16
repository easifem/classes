!> author: Shion Shimizu
! date: 2026-11-27
! summary: Normalized value of the yield function
!
! `p_c` = 100. MCC at p = 50, q = 0: (50 (50 - 100)) / 100^2 = -0.25. OCC at
! p = `p_c`, q = 0: 0. A non-positive `p_c` gives 1.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0D-14

CALL e%SetQuietMode(math%yes)

! Test 1: MCC, OCC, p_c = 0
BLOCK
  TYPE(AdditiveCamClayModel_) :: mcc, occ
  REAL(DFP) :: stress(6), internal(10)

  CALL mcc%SetParam(yieldType="modified", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP)
  CALL occ%SetParam(yieldType="original", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP)
  internal = math%zero
  internal(2) = 100.0_DFP
  stress = math%zero
  stress(1:3) = -50.0_DFP
  CALL OK(ABS(mcc%GetYieldFunction(mcc%GetDefaultProps(), stress, &
                                   internal) + 0.25_DFP) .LT. tol, &
          "GetYieldFunction: MCC inside")
  stress(1:3) = -100.0_DFP
  CALL OK(ABS(occ%GetYieldFunction(occ%GetDefaultProps(), stress, &
                                   internal)) .LT. tol, &
          "GetYieldFunction: OCC at the corner")
  internal(2) = math%zero
  CALL OK(mcc%GetYieldFunction(mcc%GetDefaultProps(), stress, internal) &
          .EQ. math%one, "GetYieldFunction: p_c = 0")
END BLOCK
END PROGRAM main
