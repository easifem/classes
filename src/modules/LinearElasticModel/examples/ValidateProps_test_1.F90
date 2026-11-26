!> author: Shion Shimizu
! date: 2026-11-26
! summary: Check the parameters of a point, isotropic and orthotropic
!
! Isotropic: positive moduli. Orthotropic: positive moduli and a positive
! definite compliance.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: cons(9) = [100.0_DFP, 50.0_DFP, 25.0_DFP, &
                                   0.2_DFP, 0.1_DFP, 0.3_DFP, &
                                   20.0_DFP, 10.0_DFP, 15.0_DFP]

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  LOGICAL(LGT) :: isok(2)
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ValidateProps(props=[100.0_DFP, 60.0_DFP], isok=isok(1))
  CALL obj%ValidateProps(props=[100.0_DFP, -60.0_DFP], isok=isok(2), &
                         msg=msg)
  CALL OK(isok(1), "ValidateProps: isotropic")
  CALL OK(.NOT. isok(2) .AND. LEN(msg) .GT. 0, &
          "ValidateProps: isotropic, negative shear modulus")
END BLOCK

! Test 2: orthotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: bad(9)
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL obj%ValidateProps(props=cons, isok=isok, msg=msg)
  CALL OK(isok .AND. LEN(msg) .EQ. 0, "ValidateProps: orthotropic")

  bad = cons
  bad(1) = -bad(1)
  CALL obj%ValidateProps(props=bad, isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "Young") .GT. 0, &
          "ValidateProps: negative Young's modulus")

  ! nu_xy nu_yx = 1.5 * 0.75 > 1
  bad = cons
  bad(4) = 1.5_DFP
  CALL obj%ValidateProps(props=bad, isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "Poisson") .GT. 0, &
          "ValidateProps: Poisson's ratio too large")
END BLOCK
END PROGRAM main
