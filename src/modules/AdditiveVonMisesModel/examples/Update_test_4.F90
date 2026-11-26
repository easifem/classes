!> author: Shion Shimizu
! date: 2026-11-26
! summary: Elastic unloading after a plastic step
!
! `E = 1e4`, `nu = 0.25`, `sigma_y = 10`, `H_iso = 200`, `H_kin = 100`.
! Shear loading to `gamma = 1e-2` is plastic. A small unloading step is
! elastic: `D = Ce`, the state does not change, and the stress increment
! is `Ce deps`.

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

REAL(DFP), PARAMETER :: EE = 1.0E4_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: loading, then unloading
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)
  REAL(DFP) :: eps0(6), eps(6), sig0(6), sig(6), ep0(6), ep(6), q0(7), &
               q(7), D(6, 6), Ce(6, 6)
  INTEGER(I4B) :: info

  CALL linear%SetElasticParam(youngsModulus=EE, poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(yieldStress=10.0_DFP, isoHardening=200.0_DFP, &
                    kinHardening=100.0_DFP)
  props = obj%GetDefaultProps()

  eps0 = math%zero
  sig0 = math%zero
  ep0 = math%zero
  q0 = math%zero
  eps = math%zero
  eps(4) = 1.0E-2_DFP
  CALL obj%Update(props=props, strain0=eps0, strain=eps, stress0=sig0, &
                  plasticStrain0=ep0, internal0=q0, stress=sig, &
                  plasticStrain=ep, internal=q, info=info)
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%plastic, &
          "Update: loading is plastic")

  eps0 = eps
  sig0 = sig
  ep0 = ep
  q0 = q
  eps(4) = eps(4) - 1.0E-4_DFP
  CALL obj%Update(props=props, strain0=eps0, strain=eps, stress0=sig0, &
                  plasticStrain0=ep0, internal0=q0, stress=sig, &
                  plasticStrain=ep, internal=q, D=D, info=info)
  CALL obj%GetElasticTangent(props=props, Ce=Ce)

  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%elastic, &
          "Update: unloading is elastic")
  CALL OK(MAXVAL(ABS(D - Ce)) .LT. 1.0E-12_DFP * EE, &
          "Update: unloading D = Ce")
  CALL OK(MAXVAL(ABS(q - q0)) .EQ. math%zero .AND. &
          MAXVAL(ABS(ep - ep0)) .EQ. math%zero, &
          "Update: state unchanged")
  CALL OK(MAXVAL(ABS(sig - sig0 - MATMUL(Ce, eps - eps0))) .LT. &
          1.0E-10_DFP * EE, "Update: stress increment = Ce deps")
END BLOCK
END PROGRAM main
