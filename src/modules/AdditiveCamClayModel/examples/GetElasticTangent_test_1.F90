!> author: Shion Shimizu
! date: 2026-11-27
! summary: Isotropic tangent of the reference moduli
!
! With K = 5000 and G = 3000 (`constantShear`): C11 = K + 4/3 G,
! C12 = K - 2/3 G, C44 = G.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0D-12, KK = 5000.0_DFP, GG = 3000.0_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: constantShear
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: Ce(6, 6)

  CALL obj%SetParam(yieldType="modified", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP, elasticity="constantShear", &
                    shearModulus=GG)
  CALL obj%GetElasticTangent(props=obj%GetDefaultProps(), Ce=Ce)
  CALL OK(ABS(Ce(1, 1) - (KK + 4.0_DFP / 3.0_DFP * GG)) .LT. tol * KK &
          .AND. ABS(Ce(1, 2) - (KK - 2.0_DFP / 3.0_DFP * GG)) .LT. tol * KK &
          .AND. ABS(Ce(4, 4) - GG) .LT. tol * KK, &
          "GetElasticTangent: isotropic tangent of K and G")
END BLOCK
END PROGRAM main
