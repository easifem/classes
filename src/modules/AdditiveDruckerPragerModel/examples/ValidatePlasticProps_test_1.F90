!> author: Shion Shimizu
! date: 2026-11-27
! summary: Admissible plastic parameters
!
! `xi` must be positive, the cohesion, `eta` and `etaBar` non-negative,
! and the hardening modulus non-negative. With the angles, `eta` and
! `xi` come from the cone.

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: none
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ValidatePlasticProps(props=[5.0_DFP, math%zero, 0.5_DFP, 0.5_DFP, &
                                1.2_DFP], isok=isok, msg=msg)
  CALL OK(isok .AND. LEN(msg) .EQ. 0, "ValidatePlasticProps: admissible")
  CALL obj%ValidatePlasticProps(props=[5.0_DFP, math%zero, 0.5_DFP, 0.5_DFP, &
                                math%zero], isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. LEN(msg) .GT. 0, "ValidatePlasticProps: xi = 0")
  CALL obj%ValidatePlasticProps(props=[-math%one, math%zero, 0.5_DFP, &
                                0.5_DFP, 1.2_DFP], isok=isok, msg=msg)
  CALL OK(.NOT. isok, "ValidatePlasticProps: negative cohesion")
  CALL obj%ValidatePlasticProps(props=[5.0_DFP, -math%one, 0.5_DFP, 0.5_DFP, &
                                1.2_DFP], isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "softening") .GT. 0, &
          "ValidatePlasticProps: softening")
END BLOCK

! Test 2: the cone from the angles
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  LOGICAL(LGT) :: isok

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetAngleParam(cohesion=5.0_DFP, frictionAngle=30.0_DFP, &
                         matchType="planeStrain")
  CALL obj%ValidatePlasticProps(props=[5.0_DFP, math%zero, 30.0_DFP, &
                                10.0_DFP], isok=isok)
  CALL OK(isok, "ValidatePlasticProps: angles")
  CALL obj%ValidatePlasticProps(props=[5.0_DFP, math%zero, 30.0_DFP, &
                                -10.0_DFP], isok=isok)
  CALL OK(.NOT. isok, "ValidatePlasticProps: negative dilatancy angle")
END BLOCK
END PROGRAM main
