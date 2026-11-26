!> author: Shion Shimizu
! date: 2026-11-26
! summary: Radial return in uniaxial stress against the exact solution
!
! `eps_11` grows to `20 sigma_y / E` in 20 steps. A local Newton method
! on the lateral strains keeps the other stresses zero. With
! `H = H_iso + H_kin`, the exact stress is
! `sigma_11 = sigma_y + E H / (E + H) (eps_11 - sigma_y / E)`. The
! consistent tangent makes the Newton method converge in a few
! iterations.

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
                        hiso = 5000.0_DFP, hkin = 3000.0_DFP
INTEGER(I4B), PARAMETER :: lat(5) = [2, 3, 4, 5, 6]

CALL e%SetQuietMode(math%yes)

! Test 1: uniaxial stress path
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)
  REAL(DFP) :: eps0(6), eps(6), sig0(6), sig(6), ep0(6), ep(6), q0(7), &
               q(7), D(6, 6), deps(5), exact, emax
  INTEGER(I4B) :: istep, iter, info, maxIterUsed

  CALL linear%SetElasticParam(youngsModulus=EE, poissonRatio=nu)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(yieldStress=sy, isoHardening=hiso, kinHardening=hkin)
  props = obj%GetDefaultProps()

  emax = 20.0_DFP * sy / EE
  eps0 = math%zero
  sig0 = math%zero
  ep0 = math%zero
  q0 = math%zero
  maxIterUsed = 0

  DO istep = 1, 20
    eps = eps0
    eps(1) = emax * REAL(istep, DFP) / 20.0_DFP

    newton_loop: DO iter = 1, 20
      CALL obj%Update(props=props, strain0=eps0, strain=eps, &
                      stress0=sig0, plasticStrain0=ep0, internal0=q0, &
                      stress=sig, plasticStrain=ep, internal=q, D=D, &
                      info=info)
      IF (MAXVAL(ABS(sig(lat))) .LT. 1.0E-10_DFP * sy) EXIT newton_loop
      CALL Solve5(D(lat, lat), -sig(lat), deps)
      eps(lat) = eps(lat) + deps
    END DO newton_loop

    maxIterUsed = MAX(maxIterUsed, iter)
    eps0 = eps
    sig0 = sig
    ep0 = ep
    q0 = q
  END DO

  exact = sy + EE * (hiso + hkin) / (EE + hiso + hkin) * (emax - sy / EE)
  CALL OK(ABS(sig0(1) - exact) .LT. 1.0E-8_DFP * exact, &
          "Update: uniaxial stress equals the exact solution")
  CALL OK(maxIterUsed .LE. 4, &
          "Update: local Newton converges in a few iterations")
END BLOCK

CONTAINS

!> Gauss elimination with partial pivoting, 5x5

SUBROUTINE Solve5(A0, b0, x)
  REAL(DFP), INTENT(IN) :: A0(5, 5), b0(5)
  REAL(DFP), INTENT(OUT) :: x(5)

  REAL(DFP) :: A(5, 5), b(5), f, rowtmp(5), btmp
  INTEGER(I4B) :: i, k, p

  A = A0
  b = b0

  DO k = 1, 5
    p = MAXLOC(ABS(A(k:5, k)), 1) + k - 1
    IF (p .NE. k) THEN
      rowtmp = A(k, :)
      A(k, :) = A(p, :)
      A(p, :) = rowtmp
      btmp = b(k)
      b(k) = b(p)
      b(p) = btmp
    END IF

    DO i = k + 1, 5
      f = A(i, k) / A(k, k)
      A(i, k:5) = A(i, k:5) - f * A(k, k:5)
      b(i) = b(i) - f * b(k)
    END DO
  END DO

  DO i = 5, 1, -1
    x(i) = (b(i) - DOT_PRODUCT(A(i, i + 1:5), x(i + 1:5))) / A(i, i)
  END DO
END SUBROUTINE Solve5
END PROGRAM main
