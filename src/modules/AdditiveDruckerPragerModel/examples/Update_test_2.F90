!> author: Shion Shimizu
! date: 2026-11-27
! summary: Apex, non-associative flow and elastic steps
!
! `E = 1e4`, `nu = 0.25`, `c = 10`, outer cone of `phi = 30` degree,
! no hardening:
!
! - hydrostatic tension returns to the apex, `s = 0` and
!   `p = (xi / eta) c`;
! - with the dilatancy of `psi = 10` degree, the cone return gives
!   `d eps_v^p / d epsBar = etaBar / xi` and a stress on the yield
!   surface;
! - a small step from zero stress is elastic, with `D = Ce`.

PROGRAM main
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: coh = 10.0_DFP, q0 = 50.0_DFP
REAL(DFP) :: eta, xi, etaBar, dummy

CALL e%SetQuietMode(math%yes)

CALL OuterCone(30.0_DFP, eta, xi)
CALL OuterCone(10.0_DFP, etaBar, dummy)

! Test 1: apex
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  REAL(DFP) :: eps(6), sig(6), pl(6), q(1), zero6(6)
  INTEGER(I4B) :: info

  CALL MakeModel(obj, eta)
  zero6 = math%zero
  eps = math%zero
  eps(1:3) = 1.0E-2_DFP
  CALL obj%Update(props=obj%GetDefaultProps(), strain0=zero6, &
                  strain=eps, stress0=zero6, plasticStrain0=zero6, &
                  internal0=[math%zero], stress=sig, plasticStrain=pl, &
                  internal=q, info=info)
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%apex, "Update: apex")
  CALL OK(MAXVAL(ABS(sig(4:6))) .LT. 1.0E-12_DFP .AND. &
          MAXVAL(ABS(sig(1:3) - sig(1))) .LT. 1.0E-10_DFP, &
          "Update: apex, deviatoric stress is zero")
  CALL OK(ABS(sig(1) - xi / eta * coh) .LT. 1.0E-10_DFP * coh, &
          "Update: apex, p = (xi / eta) c")
END BLOCK

! Test 2: non-associative cone return
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  REAL(DFP) :: eps(6), sig0(6), sig(6), pl(6), q(1), ratio, phiVal, &
               zero6(6)
  INTEGER(I4B) :: info

  CALL MakeModel(obj, etaBar)
  zero6 = math%zero
  sig0 = math%zero
  sig0(1:3) = -q0
  eps = math%zero
  eps(4) = 2.0E-2_DFP
  eps(1) = -1.0E-3_DFP
  CALL obj%Update(props=obj%GetDefaultProps(), strain0=zero6, &
                  strain=eps, stress0=sig0, plasticStrain0=zero6, &
                  internal0=[math%zero], stress=sig, plasticStrain=pl, &
                  internal=q, info=info)
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%plastic, &
          "Update: cone return")
  ratio = SUM(pl(1:3)) / q(1)
  CALL OK(ABS(ratio - etaBar / xi) .LT. 1.0E-8_DFP, &
          "Update: non-associative dilatancy ratio")
  phiVal = obj%GetYieldFunction(props=obj%GetDefaultProps(), stress=sig, &
                                internal=q)
  CALL OK(ABS(phiVal) .LT. 1.0E-8_DFP * coh, &
          "Update: stress on the yield surface")
END BLOCK

! Test 3: elastic step
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  REAL(DFP) :: eps(6), sig(6), pl(6), q(1), D(6, 6), Ce(6, 6), zero6(6)
  INTEGER(I4B) :: info

  CALL MakeModel(obj, eta)
  zero6 = math%zero
  eps = math%zero
  eps(4) = 1.0E-5_DFP
  CALL obj%Update(props=obj%GetDefaultProps(), strain0=zero6, &
                  strain=eps, stress0=zero6, plasticStrain0=zero6, &
                  internal0=[math%zero], stress=sig, plasticStrain=pl, &
                  internal=q, D=D, info=info)
  CALL obj%GetElasticTangent(props=obj%GetDefaultProps(), Ce=Ce)
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%elastic .AND. &
          MAXVAL(ABS(D - Ce)) .EQ. math%zero .AND. &
          q(1) .EQ. math%zero, "Update: elastic step")
END BLOCK

CONTAINS

!> `eta` and `xi` of the outer cone, with the angle in degree

SUBROUTINE OuterCone(angle, eta, xi)
  REAL(DFP), INTENT(IN) :: angle
  REAL(DFP), INTENT(OUT) :: eta
  REAL(DFP), INTENT(OUT) :: xi

  REAL(DFP) :: rad, denom

  rad = angle * math%pi / 180.0_DFP
  denom = SQRT(math%three) * (math%three - SIN(rad))
  eta = 6.0_DFP * SIN(rad) / denom
  xi = 6.0_DFP * COS(rad) / denom
END SUBROUTINE OuterCone

!> Model with the cone parameters, E = 1e4 and nu = 0.25

SUBROUTINE MakeModel(obj, etaBar)
  TYPE(AdditiveDruckerPragerModel_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: etaBar

  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetElasticParam(youngsModulus=1.0E4_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(cohesion=coh, eta=eta, etaBar=etaBar, xi=xi)
END SUBROUTINE MakeModel
END PROGRAM main
