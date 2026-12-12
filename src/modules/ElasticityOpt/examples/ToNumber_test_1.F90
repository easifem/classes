!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing ToNumber method of ElasticityOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the short names give their elasticity type
BLOCK
  CALL OK(TypeElasticityOpt%ToNumber("ISO") .EQ. &
          TypeElasticityOpt%isotropic, "ToNumber: ISO")
  CALL OK(TypeElasticityOpt%ToNumber("ANISO") .EQ. &
          TypeElasticityOpt%anisotropic, "ToNumber: ANISO")
  CALL OK(TypeElasticityOpt%ToNumber("ORTHO") .EQ. &
          TypeElasticityOpt%orthotropic, "ToNumber: ORTHO")
  CALL OK(TypeElasticityOpt%ToNumber("TRANS") .EQ. &
          TypeElasticityOpt%transIsotropic, "ToNumber: TRANS")
END BLOCK

! Test 2: full names in any case
BLOCK
  CALL OK(TypeElasticityOpt%ToNumber("isotropic") .EQ. &
          TypeElasticityOpt%isotropic, "ToNumber: isotropic")
  CALL OK(TypeElasticityOpt%ToNumber("Anisotropic") .EQ. &
          TypeElasticityOpt%anisotropic, "ToNumber: Anisotropic")
  CALL OK(TypeElasticityOpt%ToNumber("ORTHOTROPIC") .EQ. &
          TypeElasticityOpt%orthotropic, "ToNumber: ORTHOTROPIC")
  CALL OK(TypeElasticityOpt%ToNumber("TransIsotropic") .EQ. &
          TypeElasticityOpt%transIsotropic, "ToNumber: TransIsotropic")
END BLOCK

! Test 3: the *_char components give their elasticity type
BLOCK
  CALL OK(TypeElasticityOpt%ToNumber( &
          TypeElasticityOpt%isotropic_char) .EQ. &
          TypeElasticityOpt%isotropic, "ToNumber: isotropic_char")
  CALL OK(TypeElasticityOpt%ToNumber( &
          TypeElasticityOpt%transIsotropic_char) .EQ. &
          TypeElasticityOpt%transIsotropic, &
          "ToNumber: transIsotropic_char")
END BLOCK

END PROGRAM main
