!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing ToString method of ElasticityOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: each elasticity type gives its short name
BLOCK
  CALL OK(TypeElasticityOpt%ToString(TypeElasticityOpt%isotropic) &
          .EQ. "ISO", "ToString: isotropic")
  CALL OK(TypeElasticityOpt%ToString(TypeElasticityOpt%anisotropic) &
          .EQ. "ANISO", "ToString: anisotropic")
  CALL OK(TypeElasticityOpt%ToString(TypeElasticityOpt%orthotropic) &
          .EQ. "ORTHO", "ToString: orthotropic")
  CALL OK(TypeElasticityOpt%ToString(TypeElasticityOpt%transIsotropic) &
          .EQ. "TRANS", "ToString: transIsotropic")
END BLOCK

! Test 2: the result has no trailing blanks
BLOCK
  CALL OK(LEN(TypeElasticityOpt%ToString( &
          TypeElasticityOpt%isotropic)) .EQ. 3, "ToString: length")
END BLOCK

! Test 3: ToNumber(ToString(i)) gives i back
BLOCK
  INTEGER(I4B) :: ids(4), ii
  LOGICAL :: isok

  ids = [TypeElasticityOpt%isotropic, TypeElasticityOpt%anisotropic, &
         TypeElasticityOpt%orthotropic, TypeElasticityOpt%transIsotropic]

  isok = .TRUE.
  DO ii = 1, SIZE(ids)
    isok = isok .AND. (TypeElasticityOpt%ToNumber( &
                       TypeElasticityOpt%ToString(ids(ii))) .EQ. ids(ii))
  END DO
  CALL OK(isok, "ToString: round trip with ToNumber")
END BLOCK

END PROGRAM main
