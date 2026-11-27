!> author: Shion Shimizu
! date: 2026-11-27
! summary: Elastic compliance of the reference moduli
!
! The compliance is the inverse of GetC.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: C invC = I
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: C(6, 6), invC(6, 6), eye(6, 6)
  INTEGER(I4B) :: nrow, ncol, ii

  CALL obj%SetParam(yieldType="modified", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP)
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL obj%GetInvC(invC=invC, nrow=nrow, ncol=ncol)
  eye = math%zero
  DO ii = 1, 6
    eye(ii, ii) = math%one
  END DO
  CALL OK(MAXVAL(ABS(MATMUL(C, invC) - eye)) .LT. 1.0D-10, &
          "GetInvC: inverse of GetC")
END BLOCK
END PROGRAM main
