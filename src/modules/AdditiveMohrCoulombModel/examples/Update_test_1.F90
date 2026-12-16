!> author: Shion Shimizu
! date: 2026-11-27
! summary: Returns to the edges, the apex and the main plane
!
! `E = 1e4`, `nu = 0.3`, `c = 10`, `phi = 30` degree, no hardening,
! from a hydrostatic stress `-50`:
!
! - triaxial compression returns to the right edge: `s_1 = s_2` and
!   `s_3 = (s_1 (1 + sin phi) - 2 c cos phi) / (1 - sin phi)`;
! - triaxial extension returns to the left edge: `s_2 = s_3` and the same
!   relation;
! - hydrostatic tension returns to the apex, `sigma = c cot(phi) I`;
! - with `psi = 10` degree, the main plane return gives `Phi = 0` and
!   `d eps_v^p / d epsBar = sin(psi) / cos(phi)`.

PROGRAM main
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK
USE VoigtUtility, ONLY: VoigtSymEigen

IMPLICIT NONE

REAL(DFP), PARAMETER :: coh = 10.0_DFP, phi = 30.0_DFP, tol = 1.0E-12_DFP
REAL(DFP) :: sphi, cphi

CALL e%SetQuietMode(math%yes)

sphi = SIN(phi * math%pi / 180.0_DFP)
cphi = COS(phi * math%pi / 180.0_DFP)

! Test 1: right and left edges
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj
  REAL(DFP) :: eps(6), sig(6), pl(6), q(1), sv(3), vecs(3, 3), s3, err, &
               zero6(6), sig0(6)
  INTEGER(I4B) :: info

  CALL MakeModel(obj, phi)
  CALL InitialState(zero6, sig0)

  eps = math%zero
  eps(1:2) = 0.005_DFP
  eps(3) = -0.01_DFP
  CALL obj%Update(props=obj%GetDefaultProps(), strain0=zero6, &
                  strain=eps, stress0=sig0, plasticStrain0=zero6, &
                  internal0=[math%zero], stress=sig, plasticStrain=pl, &
                  internal=q, info=info)
  CALL VoigtSymEigen(sig, sv, vecs)
  s3 = (sv(1) * (math%one + sphi) - math%two * coh * cphi) / &
       (math%one - sphi)
  err = MAX(ABS(sv(1) - sv(2)), ABS(sv(3) - s3)) / ABS(s3)
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%plastic .AND. &
          err .LT. tol, "Update: triaxial compression, right edge")

  eps = math%zero
  eps(1:2) = -0.005_DFP
  eps(3) = 0.01_DFP
  CALL obj%Update(props=obj%GetDefaultProps(), strain0=zero6, &
                  strain=eps, stress0=sig0, plasticStrain0=zero6, &
                  internal0=[math%zero], stress=sig, plasticStrain=pl, &
                  internal=q, info=info)
  CALL VoigtSymEigen(sig, sv, vecs)
  s3 = (sv(1) * (math%one + sphi) - math%two * coh * cphi) / &
       (math%one - sphi)
  err = MAX(ABS(sv(2) - sv(3)), ABS(sv(3) - s3)) / ABS(s3)
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%plastic .AND. &
          err .LT. tol, "Update: triaxial extension, left edge")
END BLOCK

! Test 2: apex
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj
  REAL(DFP) :: eps(6), sig(6), pl(6), q(1), err, zero6(6), sig0(6)
  INTEGER(I4B) :: info

  CALL MakeModel(obj, phi)
  CALL InitialState(zero6, sig0)
  eps = math%zero
  eps(1:3) = 0.05_DFP
  CALL obj%Update(props=obj%GetDefaultProps(), strain0=zero6, &
                  strain=eps, stress0=sig0, plasticStrain0=zero6, &
                  internal0=[math%zero], stress=sig, plasticStrain=pl, &
                  internal=q, info=info)
  err = (MAXVAL(ABS(sig(1:3) - coh * cphi / sphi)) + &
         MAXVAL(ABS(sig(4:6)))) / coh
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%apex .AND. &
          err .LT. tol, "Update: apex, sigma = c cot(phi)")
END BLOCK

! Test 3: main plane, non-associative
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj
  REAL(DFP) :: eps(6), sig(6), pl(6), q(1), ratio, exact, err, &
               zero6(6), sig0(6)
  INTEGER(I4B) :: info

  CALL MakeModel(obj, 10.0_DFP)
  CALL InitialState(zero6, sig0)
  eps = [-0.012_DFP, 0.003_DFP, 0.009_DFP, 0.004_DFP, math%zero, &
         math%zero]
  CALL obj%Update(props=obj%GetDefaultProps(), strain0=zero6, &
                  strain=eps, stress0=sig0, plasticStrain0=zero6, &
                  internal0=[math%zero], stress=sig, plasticStrain=pl, &
                  internal=q, info=info)
  ratio = SUM(pl(1:3)) / q(1)
  exact = SIN(10.0_DFP * math%pi / 180.0_DFP) / cphi
  err = ABS(obj%GetYieldFunction(props=obj%GetDefaultProps(), stress=sig, &
                                 internal=q)) / coh
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%plastic .AND. &
          err .LT. 1.0E-10_DFP, "Update: main plane, Phi = 0")
  CALL OK(ABS(ratio - exact) .LT. 1.0E-10_DFP, &
          "Update: main plane, dilatancy ratio")
END BLOCK

CONTAINS

!> Model with c, phi and the dilatancy angle psi, E = 1e4, nu = 0.3

SUBROUTINE MakeModel(obj, psi)
  TYPE(AdditiveMohrCoulombModel_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: psi

  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetElasticParam(youngsModulus=1.0E4_DFP, &
                              poissonRatio=0.3_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(cohesion=coh, frictionAngle=phi, dilatancyAngle=psi)
END SUBROUTINE MakeModel

!> Zero strain and the hydrostatic stress -50

SUBROUTINE InitialState(zero6, sig0)
  REAL(DFP), INTENT(OUT) :: zero6(6)
  REAL(DFP), INTENT(OUT) :: sig0(6)

  zero6 = math%zero
  sig0 = math%zero
  sig0(1:3) = -50.0_DFP
END SUBROUTINE InitialState
END PROGRAM main
