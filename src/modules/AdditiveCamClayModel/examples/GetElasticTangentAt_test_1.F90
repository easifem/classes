!> author: Shion Shimizu
! date: 2026-11-27
! summary: Elastic tangent at a stress and internal state
!
! Hypoelastic (`constantShear`): K = p / kappa* at the pressure of the stress,
! the reference pressure if p <= 0. Hyperelastic at zero elastic strain:
! K = `pRef` / kappa*, G = mu0 + alpha `pRef`, no coupling.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0D-12

CALL e%SetQuietMode(math%yes)

! Test 1: constantShear at p = 200 and in tension
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: Ce(6, 6), stress(6), internal(10)

  CALL obj%SetParam(yieldType="modified", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP, elasticity="constantShear", &
                    shearModulus=3000.0_DFP)
  internal = math%zero
  stress = math%zero
  stress(1:3) = -200.0_DFP
  CALL obj%GetElasticTangentAt(props=obj%GetDefaultProps(), stress=stress, &
                               internal=internal, Ce=Ce)
  CALL OK(ABS(Ce(1, 2) - (10000.0_DFP - 2000.0_DFP)) .LT. tol * 1.0D4 &
          .AND. ABS(Ce(4, 4) - 3000.0_DFP) .LT. tol * 1.0D4, &
          "GetElasticTangentAt: K = p / kappa*")
  stress(1:3) = 10.0_DFP
  CALL obj%GetElasticTangentAt(props=obj%GetDefaultProps(), stress=stress, &
                               internal=internal, Ce=Ce)
  CALL OK(ABS(Ce(1, 2) - (5000.0_DFP - 2000.0_DFP)) .LT. tol * 1.0D4, &
          "GetElasticTangentAt: tension uses pRef")
END BLOCK

! Test 2: hyperelastic at zero elastic strain
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: Ce(6, 6), stress(6), internal(10), GG

  CALL obj%SetParam(yieldType="modified", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP, elasticity="hyperelastic", &
                    shearModulus=3000.0_DFP, couplingCoefficient=20.0_DFP)
  internal = math%zero
  stress = math%zero
  GG = 3000.0_DFP + 20.0_DFP * 100.0_DFP
  CALL obj%GetElasticTangentAt(props=obj%GetDefaultProps(), stress=stress, &
                               internal=internal, Ce=Ce)
  CALL OK(ABS(Ce(1, 2) - (5000.0_DFP - 2.0_DFP / 3.0_DFP * GG)) .LT. &
          tol * 1.0D4 .AND. ABS(Ce(4, 4) - GG) .LT. tol * 1.0D4 .AND. &
          MAXVAL(ABS(Ce - TRANSPOSE(Ce))) .LT. tol * 1.0D4, &
          "GetElasticTangentAt: hyperelastic at zero elastic strain")
END BLOCK
END PROGRAM main
