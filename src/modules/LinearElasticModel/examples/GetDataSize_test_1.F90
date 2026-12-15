!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Size of the data vector of each elasticity type
!
! GetDataSize returns the number of values that GetData writes, the
! number of parameters of the elasticity type:
!
! - isotropic: 2 (bulk and shear modulus),
! - anisotropic: 21 (upper triangle of the 6 by 6 matrix C),
! - orthotropic: 9,
! - transverse isotropic: 5.
!
! The test changes the type with SetElasticityType and checks each size.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

TYPE(LinearElasticModel_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic
CALL obj%SetElasticityType(TypeElasticityOpt%isotropic)
CALL OK(obj%GetDataSize() .EQ. 2, "isotropic: 2")

! Test 2: anisotropic
CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
CALL OK(obj%GetDataSize() .EQ. 21, "anisotropic: 21")

! Test 3: orthotropic
CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
CALL OK(obj%GetDataSize() .EQ. 9, "orthotropic: 9")

! Test 4: transverse isotropic
CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                           symmetryAxis=3)
CALL OK(obj%GetDataSize() .EQ. 5, "transverse isotropic: 5")
END PROGRAM main
