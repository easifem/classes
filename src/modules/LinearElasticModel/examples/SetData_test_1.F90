!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the data vector of a linear elastic model
!
! SetData is the inverse of GetData: it reads the material data from a
! vector, in the layout of the elasticity type. GetData gives the same
! vector back.
!
! - Isotropic: [lambda, G] sets lambda and G.
! - Anisotropic: 21 values fill the lower triangle of C, column by
!   column, and the upper triangle by symmetry.
! - Orthotropic: 9 values: the diagonal of C, then C(1,2), C(2,3),
!   C(1,3).
!
! The tests check the round trip SetData then GetData for each type,
! and a few entries of C.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: DATA(2), lambda, G
  INTEGER(I4B) :: tsize

  CALL obj%SetParam(elasticityType=TypeElasticityOpt%isotropic)
  CALL obj%SetData([2.0_DFP, 0.5_DFP])
  CALL obj%GetParam(lambda=lambda, G=G)
  CALL OK(lambda .EQ. 2.0_DFP .AND. G .EQ. 0.5_DFP, &
          "isotropic: lambda and G")
  CALL obj%GetData(DATA=DATA, tsize=tsize)
  CALL OK(tsize .EQ. 2 .AND. ALL(DATA .EQ. [2.0_DFP, 0.5_DFP]), &
          "isotropic: round trip")
END BLOCK

! Test 2: anisotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: data0(21), DATA(21), C(6, 6)
  INTEGER(I4B) :: tsize, ii, nrow, ncol

  data0 = [(REAL(ii, DFP), ii=1, 21)]
  CALL obj%SetParam(elasticityType=TypeElasticityOpt%anisotropic)
  CALL obj%SetData(data0)
  CALL obj%GetData(DATA=DATA, tsize=tsize)
  CALL OK(tsize .EQ. 21 .AND. ALL(DATA .EQ. data0), &
          "anisotropic: round trip")
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL OK(ALL(C .EQ. TRANSPOSE(C)), "anisotropic: C is symmetric")
  CALL OK(C(2, 1) .EQ. 2.0_DFP .AND. C(2, 2) .EQ. 7.0_DFP, &
          "anisotropic: C(2,1) and C(2,2)")
END BLOCK

! Test 3: orthotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: data0(9), DATA(9), C(6, 6)
  INTEGER(I4B) :: tsize, ii, nrow, ncol

  data0 = [(REAL(ii, DFP), ii=1, 9)]
  CALL obj%SetParam(elasticityType=TypeElasticityOpt%orthotropic)
  CALL obj%SetData(data0)
  CALL obj%GetData(DATA=DATA, tsize=tsize)
  CALL OK(tsize .EQ. 9 .AND. ALL(DATA .EQ. data0), &
          "orthotropic: round trip")
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL OK(C(1, 2) .EQ. 7.0_DFP .AND. C(2, 1) .EQ. 7.0_DFP .AND. &
          C(3, 1) .EQ. 9.0_DFP, "orthotropic: off-diagonal entries")
END BLOCK

END PROGRAM main
