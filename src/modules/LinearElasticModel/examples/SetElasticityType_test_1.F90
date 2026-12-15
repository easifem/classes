!> author: Shion Shimizu
! date: 2026-11-26
! summary: Set the elasticity type and the axis of symmetry
!
! A change of the type sets the default parameters to zeros of the new
! size. The same type again keeps them.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: cons(9) = [100.0_DFP, 50.0_DFP, 25.0_DFP, &
                                   0.2_DFP, 0.1_DFP, 0.3_DFP, &
                                   20.0_DFP, 10.0_DFP, 15.0_DFP]

CALL e%SetQuietMode(math%yes)

! Test 1: from isotropic to orthotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  props = obj%GetDefaultProps()

  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%orthotropic, &
          "SetElasticityType: orthotropic")
  CALL OK(SIZE(props) .EQ. 9, "SetElasticityType: nine parameters")
  CALL OK(ALL(props .EQ. math%zero), "SetElasticityType: zeros")
END BLOCK

! Test 2: the same type keeps the default parameters
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL obj%SetDefaultProps(cons)
  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  props = obj%GetDefaultProps()

  CALL OK(ALL(props .EQ. cons), "SetElasticityType: same type")
END BLOCK

! Test 3: transversely isotropic about y, then isotropic again
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=2)
  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%transIsotropic &
          .AND. SIZE(obj%GetDefaultProps()) .EQ. 5, &
          "SetElasticityType: transversely isotropic")

  CALL obj%SetElasticityType(TypeElasticityOpt%isotropic)
  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  CALL OK(obj%GetTotalProps() .EQ. 2 .AND. &
          ALL(obj%GetDefaultProps() .EQ. [100.0_DFP, 60.0_DFP]), &
          "SetElasticityType: isotropic again")
END BLOCK
END PROGRAM main
