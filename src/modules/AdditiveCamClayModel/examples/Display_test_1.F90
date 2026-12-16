!> author: Shion Shimizu
! date: 2026-11-27
! summary: Display the content
!
! Display prints the model and its options.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: display after SetParam
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj

  CALL obj%SetParam(yieldType="modified", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP)
  CALL obj%Display("Cam clay")
  CALL OK(.TRUE., "Display: no error")
END BLOCK
END PROGRAM main
