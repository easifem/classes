!> author: Shion Shimizu
! date: 2026-11-27
! summary: Elastic tangent of the reference moduli
!
! The same tangent as GetElasticTangent of the default parameters.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: 3D tangent
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: C(6, 6), Ce(6, 6)
  INTEGER(I4B) :: nrow, ncol

  CALL obj%SetParam(yieldType="original", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP)
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL obj%GetElasticTangent(props=obj%GetDefaultProps(), Ce=Ce)
  CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 6 .AND. &
          MAXVAL(ABS(C - Ce)) .LT. 1.0D-12 * MAXVAL(ABS(Ce)), &
          "GetC: tangent of the reference moduli")
END BLOCK
END PROGRAM main
