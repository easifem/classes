!> author: Shion Shimizu
! date: 2026-11-26
! summary: Parameters from the inputs of the other elasticity types
!
! Orthotropic and transversely isotropic: the values in order.
! Anisotropic: the upper triangle of the stiffness; the lower triangle is
! not read. The model refuses a missing input.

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

! Test 1: orthotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: props(9)
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL obj%PropsFromInput(vals=cons, isGiven=[.TRUE., .TRUE., .TRUE.], &
                          props=props, isok=isok, msg=msg)
  CALL OK(isok .AND. ALL(props .EQ. cons), "PropsFromInput: orthotropic")

  CALL obj%PropsFromInput(vals=cons, isGiven=[.TRUE., .FALSE., .TRUE.], &
                          props=props, isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. LEN(msg) .GT. 0, &
          "PropsFromInput: orthotropic, missing input")
END BLOCK

! Test 2: transversely isotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: props(5)
  REAL(DFP), PARAMETER :: vals(5) = [100.0_DFP, 40.0_DFP, 0.25_DFP, &
                                     0.2_DFP, 15.0_DFP]
  LOGICAL(LGT) :: isok

  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=3)
  CALL obj%PropsFromInput(vals=vals, isGiven=[.TRUE., .TRUE., .TRUE.], &
                          props=props, isok=isok)
  CALL OK(isok .AND. ALL(props .EQ. vals), &
          "PropsFromInput: transversely isotropic")
END BLOCK

! Test 3: anisotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: C(6, 6), props(21)
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  C = IsotropicC(100.0_DFP, 60.0_DFP)
  C(1, 4) = 5.0_DFP
  C(4, 1) = 5.0_DFP

  CALL obj%PropsFromInput(vals=RESHAPE(C, [36]), isGiven=[.TRUE.], &
                          props=props, isok=isok, msg=msg)
  CALL OK(isok, "PropsFromInput: anisotropic")
  CALL OK(ALL(props([1, 4, 7, 21]) .EQ. &
              [C(1, 1), 5.0_DFP, C(2, 2), C(6, 6)]), &
          "PropsFromInput: anisotropic, upper triangle")

  ! the lower triangle is not read
  C(4, 1) = 6.0_DFP
  CALL obj%PropsFromInput(vals=RESHAPE(C, [36]), isGiven=[.TRUE.], &
                          props=props, isok=isok, msg=msg)
  CALL OK(isok .AND. props(4) .EQ. 5.0_DFP, &
          "PropsFromInput: anisotropic, lower triangle not read")

  CALL obj%PropsFromInput(vals=RESHAPE(C, [36]), isGiven=[.FALSE.], &
                          props=props, isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. LEN(msg) .GT. 0, &
          "PropsFromInput: anisotropic, not given")
END BLOCK
CONTAINS

! isotropic tangent of K and G, by GetElasticTangent of an isotropic model
FUNCTION IsotropicC(bulkModulus, shearModulus) RESULT(ans)
  REAL(DFP), INTENT(IN) :: bulkModulus, shearModulus
  REAL(DFP) :: ans(6, 6)
  TYPE(LinearElasticModel_) :: iso

  CALL iso%GetElasticTangent(props=[bulkModulus, shearModulus], Ce=ans)
END FUNCTION IsotropicC

END PROGRAM main
