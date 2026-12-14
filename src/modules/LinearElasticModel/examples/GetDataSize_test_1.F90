!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Size of the data vector of each elasticity type
!
! GetDataSize returns the number of values that GetData writes:
!
! - isotropic: 2 (lambda and G),
! - anisotropic: 21 (lower triangle of the 6 by 6 matrix C),
! - orthotropic: 9,
! - transverse isotropic: 5.
!
! The test changes the type with SetParam and checks each size.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinearElasticModel_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic
CALL obj%SetParam(elasticityType=TypeElasticityOpt%isotropic)
CALL OK(obj%GetDataSize() .EQ. 2, "isotropic: 2")

! Test 2: anisotropic
CALL obj%SetParam(elasticityType=TypeElasticityOpt%anisotropic)
CALL OK(obj%GetDataSize() .EQ. 21, "anisotropic: 21")

! Test 3: orthotropic
CALL obj%SetParam(elasticityType=TypeElasticityOpt%orthotropic)
CALL OK(obj%GetDataSize() .EQ. 9, "orthotropic: 9")

! Test 4: transverse isotropic
CALL obj%SetParam(elasticityType=TypeElasticityOpt%transIsotropic)
CALL OK(obj%GetDataSize() .EQ. 5, "transverse isotropic: 5")

END PROGRAM main
