!> author: Shion Shimizu
! date: 2026-11-26
! summary: Consistent tangent against finite differences
!
! `E = 1e4`, `nu = 0.3`, `sigma_y = 10`, `H_iso = 300`, `H_kin = 200`. A
! first plastic step leaves a back stress. Central differences then check
! the tangent of a second plastic step from that state.

PROGRAM main
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: tangent of a plastic step with back stress
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)
  REAL(DFP) :: eps0(6), eps(6), sig0(6), sig(6), ep0(6), ep(6), q0(7), &
               q(7), D(6, 6), Dfd(6, 6), sp(6), sm(6), epert(6), h, err
  INTEGER(I4B) :: info, info2, jj

  CALL linear%SetElasticParam(youngsModulus=1.0E4_DFP, &
                              poissonRatio=0.3_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(yieldStress=10.0_DFP, isoHardening=300.0_DFP, &
                    kinHardening=200.0_DFP)
  props = obj%GetDefaultProps()

  eps0 = math%zero
  sig0 = math%zero
  ep0 = math%zero
  q0 = math%zero
  eps = [3.0_DFP, -math%one, -math%half, math%two, math%half, &
         -math%one] * 1.0E-3_DFP
  CALL obj%Update(props=props, strain0=eps0, strain=eps, stress0=sig0, &
                  plasticStrain0=ep0, internal0=q0, stress=sig, &
                  plasticStrain=ep, internal=q, info=info)
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%plastic, &
          "Update: first step plastic")

  eps0 = eps
  sig0 = sig
  ep0 = ep
  q0 = q
  eps = eps0 + [-math%half, math%two, -math%half, math%one, -math%two, &
                1.5_DFP] * 1.0E-3_DFP
  CALL obj%Update(props=props, strain0=eps0, strain=eps, stress0=sig0, &
                  plasticStrain0=ep0, internal0=q0, stress=sig, &
                  plasticStrain=ep, internal=q, D=D, info=info)

  h = 1.0E-7_DFP * MAX(MAXVAL(ABS(eps)), 1.0E-6_DFP)
  DO jj = 1, 6
    epert = eps
    epert(jj) = epert(jj) + h
    CALL obj%Update(props=props, strain0=eps0, strain=epert, &
                    stress0=sig0, plasticStrain0=ep0, internal0=q0, &
                    stress=sp, plasticStrain=ep, internal=q, info=info2)
    epert(jj) = epert(jj) - math%two * h
    CALL obj%Update(props=props, strain0=eps0, strain=epert, &
                    stress0=sig0, plasticStrain0=ep0, internal0=q0, &
                    stress=sm, plasticStrain=ep, internal=q, info=info2)
    Dfd(:, jj) = (sp - sm) / (math%two * h)
  END DO

  err = MAXVAL(ABS(D - Dfd)) / MAXVAL(ABS(D))
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%plastic .AND. &
          err .LT. 1.0E-6_DFP, "Update: consistent tangent")
END BLOCK
END PROGRAM main
