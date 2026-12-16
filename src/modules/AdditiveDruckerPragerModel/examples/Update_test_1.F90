!> author: Shion Shimizu
! date: 2026-11-27
! summary: Consistent tangent against central finite differences
!
! `E = 1e4`, `nu = 0.3`, `c = 5`, `H = 100`, outer cone of
! `phi = 30` degree. From a hydrostatic stress `-20`: the cone return
! with associative flow, and with `psi = 10` degree (unsymmetric
! tangent). From zero stress: the apex return in hydrostatic tension.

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

REAL(DFP), PARAMETER :: tol = 1.0E-6_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: cone, associative and non-associative
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  REAL(DFP) :: sig0(6), eps(6), err
  INTEGER(I4B) :: info

  sig0 = math%zero
  sig0(1:3) = -20.0_DFP
  eps = [-1.0_DFP, 0.5_DFP, 0.2_DFP, 3.0_DFP, math%one, -math%two] * &
        3.0E-3_DFP

  CALL MakeModel(obj, 30.0_DFP)
  CALL FDTangent(obj, eps, sig0, err, info)
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%plastic .AND. &
          err .LT. tol, "Update: associative cone tangent")

  CALL MakeModel(obj, 10.0_DFP)
  CALL FDTangent(obj, eps, sig0, err, info)
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%plastic .AND. &
          err .LT. tol, "Update: non-associative cone tangent")
END BLOCK

! Test 2: apex
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  REAL(DFP) :: sig0(6), eps(6), err
  INTEGER(I4B) :: info

  sig0 = math%zero
  eps = [math%two, math%two, math%two, 0.1_DFP, math%zero, math%zero] * &
        1.0E-2_DFP

  CALL MakeModel(obj, 10.0_DFP)
  CALL FDTangent(obj, eps, sig0, err, info)
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%apex .AND. &
          err .LT. tol, "Update: apex tangent")
END BLOCK

CONTAINS

!> Outer cone of 30 degree with the dilatancy angle psi

SUBROUTINE MakeModel(obj, psi)
  TYPE(AdditiveDruckerPragerModel_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: psi

  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetElasticParam(youngsModulus=1.0E4_DFP, &
                              poissonRatio=0.3_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetAngleParam(cohesion=5.0_DFP, frictionAngle=30.0_DFP, &
                         dilatancyAngle=psi, matchType="outerCone", &
                         hardening=100.0_DFP)
END SUBROUTINE MakeModel

!> Relative difference of the consistent tangent and the central finite
! difference, from zero strain and zero internal variables to strain

SUBROUTINE FDTangent(obj, strain, stress0, err, info)
  TYPE(AdditiveDruckerPragerModel_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: strain(6)
  REAL(DFP), INTENT(IN) :: stress0(6)
  REAL(DFP), INTENT(OUT) :: err
  INTEGER(I4B), INTENT(OUT) :: info

  REAL(DFP) :: D(6, 6), Dfd(6, 6), sig(6), sp(6), sm(6), ep(6), em(6), &
               h, zero6(6), pl(6), q(1)
  INTEGER(I4B) :: jj, infoFD

  zero6 = math%zero
  CALL obj%Update(props=obj%GetDefaultProps(), strain0=zero6, &
                  strain=strain, stress0=stress0, plasticStrain0=zero6, &
                  internal0=[math%zero], stress=sig, plasticStrain=pl, &
                  internal=q, D=D, info=info)

  h = 1.0E-7_DFP * MAX(MAXVAL(ABS(strain)), 1.0E-6_DFP)
  DO jj = 1, 6
    ep = strain
    em = strain
    ep(jj) = ep(jj) + h
    em(jj) = em(jj) - h
    CALL obj%Update(props=obj%GetDefaultProps(), strain0=zero6, &
                    strain=ep, stress0=stress0, plasticStrain0=zero6, &
                    internal0=[math%zero], stress=sp, plasticStrain=pl, &
                    internal=q, info=infoFD)
    CALL obj%Update(props=obj%GetDefaultProps(), strain0=zero6, &
                    strain=em, stress0=stress0, plasticStrain0=zero6, &
                    internal0=[math%zero], stress=sm, plasticStrain=pl, &
                    internal=q, info=infoFD)
    Dfd(:, jj) = (sp - sm) / (math%two * h)
  END DO

  err = MAXVAL(ABS(D - Dfd)) / MAXVAL(ABS(D))
END SUBROUTINE FDTangent
END PROGRAM main
