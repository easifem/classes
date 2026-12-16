!> author: Shion Shimizu
! date: 2026-11-27
! summary: Consistent tangent against central finite differences
!
! `E = 1e4`, `nu = 0.3`, `c = 10`, `phi = 30` degree. The committed
! stress is general (rotated principal axes), and `epsBar = 1e-3`. The
! cases are the elastic, main plane, right edge, left edge and apex
! returns. Each runs without and with hardening, associative and with
! `psi = 10` degree. The test skips the apex of perfect plasticity, where
! `D = 0`.

PROGRAM main
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: hards(2) = [0.0_DFP, 500.0_DFP], &
                        psis(2) = [30.0_DFP, 10.0_DFP]

CALL e%SetQuietMode(math%yes)

! Test 1: all returns
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP) :: err, errMax
  INTEGER(I4B) :: ih, ip, icase

  CALL linear%SetElasticParam(youngsModulus=1.0E4_DFP, &
                              poissonRatio=0.3_DFP)
  CALL obj%SetElasticModel(linear)

  errMax = math%zero
  loop_h: DO ih = 1, 2
    loop_psi: DO ip = 1, 2
      CALL obj%SetParam(cohesion=10.0_DFP, frictionAngle=30.0_DFP, &
                        dilatancyAngle=psis(ip), hardening=hards(ih))
      DO icase = 1, 5
        CALL FDTangent(obj, icase, err)
        errMax = MAX(errMax, err)
      END DO
    END DO loop_psi
  END DO loop_h

  CALL OK(errMax .LT. 1.0E-5_DFP, "Update: consistent tangent")
END BLOCK

CONTAINS

!> Strain of a case: 1 elastic, 2 main plane, 3 right edge, 4 left edge,
! 5 apex

FUNCTION CaseStrain(icase) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: icase
  REAL(DFP) :: ans(6)

  SELECT CASE (icase)
  CASE (1)
    ans = [-1.0E-4_DFP, 0.5E-4_DFP, 0.2E-4_DFP, 1.0E-4_DFP, 0.0_DFP, &
           0.0_DFP]
  CASE (2)
    ans = [-1.2E-2_DFP, 0.3E-2_DFP, 0.9E-2_DFP, 0.6E-2_DFP, 0.1E-2_DFP, &
           0.03E-2_DFP]
  CASE (3)
    ans = [0.5E-2_DFP, 0.52E-2_DFP, -1.0E-2_DFP, 0.01E-2_DFP, 0.0_DFP, &
           0.005E-2_DFP]
  CASE (4)
    ans = [-0.5E-2_DFP, -0.52E-2_DFP, 1.0E-2_DFP, 0.01E-2_DFP, &
           0.005E-2_DFP, 0.0_DFP]
  CASE DEFAULT
    ans = [3.0E-2_DFP, 3.1E-2_DFP, 2.9E-2_DFP, 1.0E-4_DFP, 0.0_DFP, &
           0.0_DFP]
  END SELECT
END FUNCTION CaseStrain

!> Relative difference of the consistent tangent and the central finite
! difference of a case; zero if the tangent is zero

SUBROUTINE FDTangent(obj, icase, err)
  TYPE(AdditiveMohrCoulombModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: icase
  REAL(DFP), INTENT(OUT) :: err

  REAL(DFP) :: D(6, 6), Dfd(6, 6), strain(6), sig0(6), sig(6), sp(6), &
               sm(6), ep(6), em(6), h, zero6(6), pl(6), q(1)
  INTEGER(I4B) :: jj, info

  zero6 = math%zero
  sig0 = [-50.0_DFP, -40.0_DFP, -60.0_DFP, math%three, -math%two, &
          math%one]
  strain = CaseStrain(icase)
  CALL obj%Update(props=obj%GetDefaultProps(), strain0=zero6, &
                  strain=strain, stress0=sig0, plasticStrain0=zero6, &
                  internal0=[1.0E-3_DFP], stress=sig, plasticStrain=pl, &
                  internal=q, D=D, info=info)

  h = 1.0E-7_DFP * MAX(MAXVAL(ABS(strain)), 1.0E-6_DFP)
  DO jj = 1, 6
    ep = strain
    em = strain
    ep(jj) = ep(jj) + h
    em(jj) = em(jj) - h
    CALL obj%Update(props=obj%GetDefaultProps(), strain0=zero6, &
                    strain=ep, stress0=sig0, plasticStrain0=zero6, &
                    internal0=[1.0E-3_DFP], stress=sp, plasticStrain=pl, &
                    internal=q, info=info)
    CALL obj%Update(props=obj%GetDefaultProps(), strain0=zero6, &
                    strain=em, stress0=sig0, plasticStrain0=zero6, &
                    internal0=[1.0E-3_DFP], stress=sm, plasticStrain=pl, &
                    internal=q, info=info)
    Dfd(:, jj) = (sp - sm) / (math%two * h)
  END DO

  err = math%zero
  IF (MAXVAL(ABS(D)) .GT. math%zero) THEN
    err = MAXVAL(ABS(D - Dfd)) / MAXVAL(ABS(D))
  END IF
END SUBROUTINE FDTangent
END PROGRAM main
