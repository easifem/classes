!> author: Shion Shimizu
! date: 2026-11-26
! summary: Radial return in simple shear against exact solutions
!
! `E = 200e3`, `nu = 0.3`, `sigma_y = 250`. Monotonic shear with mixed
! hardening, in 100 steps and in 1 step. Cyclic shear with pure kinematic
! hardening (Bauschinger effect) and with pure isotropic hardening.

PROGRAM main
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: EE = 200.0E3_DFP, nu = 0.3_DFP, sy = 250.0_DFP, &
                        tol = 1.0E-10_DFP
REAL(DFP) :: G, tauy, gmax

CALL e%SetQuietMode(math%yes)

G = EE / (math%two * (math%one + nu))
tauy = sy / SQRT(math%three)
gmax = 10.0_DFP * tauy / G

! Test 1: monotonic shear, mixed hardening
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj
  REAL(DFP) :: h, slope, tauExact, tau

  CALL MakeModel(obj, 2000.0_DFP, 1000.0_DFP)
  h = (2000.0_DFP + 1000.0_DFP) / math%three
  slope = G * h / (G + h)
  tauExact = tauy + slope * (gmax - tauy / G)

  CALL ShearPath(obj, [gmax], 100, tau)
  CALL OK(ABS(tau - tauExact) .LT. tol * tauExact, &
          "Update: monotonic shear, 100 steps")
  CALL ShearPath(obj, [gmax], 1, tau)
  CALL OK(ABS(tau - tauExact) .LT. tol * tauExact, &
          "Update: monotonic shear, 1 step")
END BLOCK

! Test 2: cyclic shear, pure kinematic and pure isotropic hardening
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj
  REAL(DFP) :: h, slope, taumax, grev, tauExact, tau

  h = 3000.0_DFP / math%three
  slope = G * h / (G + h)
  taumax = tauy + slope * (gmax - tauy / G)

  ! reverse yield at tau = taumax - 2 tauy, at gamma = gmax - 2 tauy / G
  CALL MakeModel(obj, math%zero, 3000.0_DFP)
  grev = gmax - math%two * tauy / G
  tauExact = taumax - math%two * tauy + slope * (-gmax - grev)
  CALL ShearPath(obj, [gmax, -gmax], 200, tau)
  CALL OK(ABS(tau - tauExact) .LT. tol * ABS(tauExact), &
          "Update: cyclic shear, kinematic hardening")

  ! reverse yield at tau = -taumax, at gamma = gmax - 2 taumax / G
  CALL MakeModel(obj, 3000.0_DFP, math%zero)
  grev = gmax - math%two * taumax / G
  tauExact = -taumax + slope * (-gmax - grev)
  CALL ShearPath(obj, [gmax, -gmax], 200, tau)
  CALL OK(ABS(tau - tauExact) .LT. tol * ABS(tauExact), &
          "Update: cyclic shear, isotropic hardening")
END BLOCK

CONTAINS

!> Model with the elastic constants E, nu and the given hardening

SUBROUTINE MakeModel(obj, hiso, hkin)
  TYPE(AdditiveVonMisesModel_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: hiso, hkin

  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetElasticParam(youngsModulus=EE, poissonRatio=nu)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(yieldStress=sy, isoHardening=hiso, kinHardening=hkin)
END SUBROUTINE MakeModel

!> Shear strain path through targets(:), nstep steps per segment; tau is
! the final shear stress `sigma_12`

SUBROUTINE ShearPath(obj, targets, nstep, tau)
  TYPE(AdditiveVonMisesModel_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: targets(:)
  INTEGER(I4B), INTENT(IN) :: nstep
  REAL(DFP), INTENT(OUT) :: tau

  REAL(DFP) :: eps0(6), eps(6), sig0(6), sig(6), ep0(6), ep(6), &
               q0(7), q(7), g0, g1
  REAL(DFP), ALLOCATABLE :: props(:)
  INTEGER(I4B) :: iseg, istep, info

  props = obj%GetDefaultProps()
  eps0 = math%zero
  sig0 = math%zero
  ep0 = math%zero
  q0 = math%zero
  g0 = math%zero

  DO iseg = 1, SIZE(targets)
    g1 = targets(iseg)
    DO istep = 1, nstep
      eps = math%zero
      eps(4) = g0 + (g1 - g0) * REAL(istep, DFP) / REAL(nstep, DFP)
      CALL obj%Update(props=props, strain0=eps0, strain=eps, &
                      stress0=sig0, plasticStrain0=ep0, internal0=q0, &
                      stress=sig, plasticStrain=ep, internal=q, info=info)
      eps0 = eps
      sig0 = sig
      ep0 = ep
      q0 = q
    END DO
    g0 = g1
  END DO

  tau = sig0(4)
END SUBROUTINE ShearPath
END PROGRAM main
