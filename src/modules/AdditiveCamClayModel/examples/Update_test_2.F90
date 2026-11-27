!> author: Shion Shimizu
! date: 2026-11-27
! summary: Undrained triaxial compression to the critical state
!
! Parameters as in `Update_test_1`, 400 isochoric steps of d `eps_1` = -1e-3
! from the normally consolidated state p0 = 100:
!
! - on the stress path:
!   `p_c` = `p_c0` (p / p0)^(-kappa / (lambda - kappa)).
!   Also f = 0 at every step;
! - at large strain the critical state is q = M p.
!   Here `p_f` = p0 (1/2)^Lambda (MCC) and `p_f` = p0 exp(-Lambda) (OCC),
!   with Lambda = (lambda - kappa) / lambda.
!
! For the hyperelastic law with coupling, `p_c`(p) and `p_f` differ from
! the exponential law. The test checks f = 0 and q -> M p.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: p0 = 100.0_DFP, lam = 0.2_DFP, kap = 0.04_DFP, &
                        MM = 1.2_DFP
CHARACTER(15), PARAMETER :: ylaws(2) = ["modified       ", &
                                        "original       "], &
                            enames(3) = ["constantPoisson", &
                                         "constantShear  ", &
                                         "hyperelastic   "]
INTEGER(I4B) :: ytype, etype

CALL e%SetQuietMode(math%yes)

! Test 1: undrained path and critical state
DO ytype = 1, 2
  DO etype = 1, 3
    BLOCK
      TYPE(AdditiveCamClayModel_) :: obj
      REAL(DFP) :: sig0(6), sig(6), eps0(6), eps(6), pl0(6), pl(6), &
                   q0(10), q(10), p, qs, pcex, pf, rLam, err
      INTEGER(I4B) :: info, ii
      LOGICAL(LGT) :: isHyper

      isHyper = etype .EQ. 3
      CALL obj%SetParam(yieldType=TRIM(ylaws(ytype)), &
                        elasticity=TRIM(enames(etype)), &
                        compressionIndex=lam, swellingIndex=kap, M=MM, &
                        voidRatio=math%one, referencePressure=p0, &
                        poissonRatio=0.3_DFP, shearModulus=3000.0_DFP, &
                        couplingCoefficient=20.0_DFP)
      sig0 = math%zero
      sig0(1:3) = -p0
      CALL obj%InitializeInternal(props=obj%GetDefaultProps(), stress=sig0, &
                                  internal=q0, info=info)
      eps0 = math%zero
      pl0 = math%zero
      err = math%zero
      p = p0
      qs = math%zero
      step_loop: DO ii = 1, 400
        eps = eps0
        eps(1) = eps(1) - 1.0D-3
        eps(2) = eps(2) + 0.5D-3
        eps(3) = eps(3) + 0.5D-3
        pl = pl0
        q = q0
        CALL obj%Update(props=obj%GetDefaultProps(), strain0=eps0, &
                        strain=eps, stress0=sig0, plasticStrain0=pl0, &
                        internal0=q0, stress=sig, plasticStrain=pl, &
                        internal=q, info=info)
        IF (info .LT. 0) THEN
          err = math%one
          EXIT step_loop
        END IF
        p = -SUM(sig(1:3)) / math%three
        qs = ABS(sig(1) - sig(2))
        IF (.NOT. isHyper) THEN
          pcex = p0 * (p / p0)**(-kap / (lam - kap))
          err = MAX(err, ABS(q(2) - pcex) / pcex)
        END IF
        err = MAX(err, ABS(obj%GetYieldFunction(obj%GetDefaultProps(), &
                                                sig, q)))
        sig0 = sig
        q0 = q
        pl0 = pl
        eps0 = eps
      END DO step_loop
      rLam = (lam - kap) / lam
      IF (ytype .EQ. 1) THEN
        pf = p0 * math%half**rLam
      ELSE
        pf = p0 * EXP(-rLam)
      END IF
      IF (.NOT. isHyper) err = MAX(err, ABS(p - pf) / pf)
      err = MAX(err, ABS(qs - MM * p) / (MM * p))
      CALL OK(err .LT. 1.0D-8, &
              "Update: undrained path, "//TRIM(ylaws(ytype))//", "// &
              TRIM(enames(etype)))
    END BLOCK
  END DO
END DO
END PROGRAM main
