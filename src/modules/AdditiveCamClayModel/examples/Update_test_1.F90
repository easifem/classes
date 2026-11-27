!> author: Shion Shimizu
! date: 2026-11-27
! summary: Zero increment and isotropic compression and unloading
!
! lambda = 0.2, kappa = 0.04, e0 = 1 (lambda* = 0.1, kappa* = 0.02),
! M = 1.2. The initial stress is isotropic, p0 = 100 (normally
! consolidated). The test runs the two yield functions and the three
! elastic laws.
!
! - A zero increment returns the initial stress (for the hyperelastic law
!   this checks the inversion of the elastic law).
! - Isotropic compression, `eps_v` = 0.1 in 6 unequal steps, follows the
!   normal compression line p = p0 exp(`eps_v` / lambda*). MCC uses a
!   smooth return and OCC uses a corner return.
! - Unloading follows
!   p = `p_max` exp(-(`eps_v`,max - `eps_v`) / kappa*).

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: p0 = 100.0_DFP, lamS = 0.1_DFP, kapS = 0.02_DFP
CHARACTER(15), PARAMETER :: ylaws(2) = ["modified       ", &
                                        "original       "], &
                            enames(3) = ["constantPoisson", &
                                         "constantShear  ", &
                                         "hyperelastic   "]
INTEGER(I4B) :: ytype, etype

CALL e%SetQuietMode(math%yes)

! Test 1: zero increment
DO ytype = 1, 2
  DO etype = 1, 3
    BLOCK
      TYPE(AdditiveCamClayModel_) :: obj
      REAL(DFP) :: sig0(6), sig(6), eps(6), pl(6), q0(10), q(10)
      INTEGER(I4B) :: info

      CALL MakeModel(obj, ytype, etype)
      sig0 = math%zero
      sig0(1:3) = -p0
      CALL obj%InitializeInternal(props=obj%GetDefaultProps(), stress=sig0, &
                                  internal=q0, info=info)
      eps = math%zero
      pl = math%zero
      q = q0
      CALL obj%Update(props=obj%GetDefaultProps(), strain0=eps, strain=eps, &
                      stress0=sig0, plasticStrain0=pl, internal0=q0, &
                      stress=sig, plasticStrain=pl, internal=q, info=info)
      CALL OK(MAXVAL(ABS(sig - sig0)) .LT. 1.0D-10 * p0, &
              "Update: zero increment, "//TRIM(ylaws(ytype))//", "// &
              TRIM(enames(etype)))
    END BLOCK
  END DO
END DO

! Test 2: isotropic compression and unloading
DO ytype = 1, 2
  DO etype = 1, 3
    BLOCK
      TYPE(AdditiveCamClayModel_) :: obj
      REAL(DFP) :: sig0(6), sig(6), eps0(6), eps(6), pl0(6), pl(6), &
                   q0(10), q(10), ev, p, pex, evMax, pMax, err
      REAL(DFP), PARAMETER :: incr(9) = [0.001_DFP, 0.009_DFP, 0.02_DFP, &
                                         0.005_DFP, 0.035_DFP, 0.03_DFP, &
                                         -0.002_DFP, -0.01_DFP, -0.008_DFP]
      INTEGER(I4B) :: info, ii

      CALL MakeModel(obj, ytype, etype)
      sig0 = math%zero
      sig0(1:3) = -p0
      CALL obj%InitializeInternal(props=obj%GetDefaultProps(), stress=sig0, &
                                  internal=q0, info=info)
      eps0 = math%zero
      pl0 = math%zero
      ev = math%zero
      evMax = math%zero
      pMax = p0
      err = math%zero
      DO ii = 1, SIZE(incr)
        ev = ev + incr(ii)
        eps = math%zero
        eps(1:3) = -ev / math%three
        pl = pl0
        q = q0
        CALL obj%Update(props=obj%GetDefaultProps(), strain0=eps0, &
                        strain=eps, stress0=sig0, plasticStrain0=pl0, &
                        internal0=q0, stress=sig, plasticStrain=pl, &
                        internal=q, info=info)
        p = -SUM(sig(1:3)) / math%three
        IF (incr(ii) .GT. math%zero) THEN
          pex = p0 * EXP(ev / lamS)
          evMax = ev
          pMax = pex
        ELSE
          pex = pMax * EXP(-(evMax - ev) / kapS)
        END IF
        err = MAX(err, ABS(p - pex) / pex)
        ! the deviatoric stress stays zero
        err = MAX(err, MAXVAL(ABS(sig(1:3) + p)) / pex)
        sig0 = sig
        q0 = q
        pl0 = pl
        eps0 = eps
      END DO
      CALL OK(err .LT. 1.0D-10, &
              "Update: isotropic NCL and unloading, "// &
              TRIM(ylaws(ytype))//", "//TRIM(enames(etype)))
    END BLOCK
  END DO
END DO

CONTAINS

!> Cam clay with the yield function ytype and the elastic law etype

SUBROUTINE MakeModel(obj, ytype, etype)
  TYPE(AdditiveCamClayModel_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: ytype
  INTEGER(I4B), INTENT(IN) :: etype

  CALL obj%SetParam(yieldType=TRIM(ylaws(ytype)), &
                    elasticity=TRIM(enames(etype)), &
                    compressionIndex=0.2_DFP, swellingIndex=0.04_DFP, &
                    M=1.2_DFP, voidRatio=math%one, referencePressure=p0, &
                    poissonRatio=0.3_DFP, shearModulus=3000.0_DFP, &
                    couplingCoefficient=20.0_DFP)
END SUBROUTINE MakeModel
END PROGRAM main
