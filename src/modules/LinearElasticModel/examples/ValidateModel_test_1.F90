!> author: Shion Shimizu
! date: 2026-11-26
! summary: Check the elasticity type and the axis of symmetry
!
! Transverse isotropy needs `symmetryAxis`, and the model refuses an
! unknown type.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic, orthotropic and anisotropic are ready
BLOCK
  TYPE(LinearElasticModel_) :: obj
  LOGICAL(LGT) :: isok(3)
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ValidateModel(isok=isok(1), msg=msg)
  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL obj%ValidateModel(isok=isok(2))
  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  CALL obj%ValidateModel(isok=isok(3))

  CALL OK(ALL(isok) .AND. LEN(msg) .EQ. 0, &
          "ValidateModel: isotropic, orthotropic, anisotropic")
END BLOCK

! Test 2: transverse isotropy with and without symmetryAxis
BLOCK
  TYPE(LinearElasticModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic)
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "symmetryAxis") .GT. 0, &
          "ValidateModel: no symmetryAxis")

  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=1)
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(isok, "ValidateModel: symmetryAxis x")
END BLOCK

! Test 3: unknown type
BLOCK
  TYPE(LinearElasticModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%SetElasticityType(99)
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "not known") .GT. 0, &
          "ValidateModel: unknown type")
END BLOCK
END PROGRAM main
