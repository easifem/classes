!> author: Shion Shimizu
! date: 2026-11-26
! summary: The other elasticity types read every given input

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: orthotropic with two of the three inputs
BLOCK
  TYPE(LinearElasticModel_) :: obj
  LOGICAL(LGT), PARAMETER :: isGiven(3) = [.TRUE., .TRUE., .FALSE.]

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL OK(obj%IsInputUsed(1, isGiven) .AND. obj%IsInputUsed(2, isGiven), &
          "IsInputUsed: given inputs")
  CALL OK(.NOT. obj%IsInputUsed(3, isGiven), "IsInputUsed: not given")
END BLOCK

! Test 2: anisotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  CALL OK(obj%IsInputUsed(1, [.TRUE.]) .AND. &
          .NOT. obj%IsInputUsed(2, [.TRUE.]), "IsInputUsed: anisotropic")
END BLOCK
END PROGRAM main
