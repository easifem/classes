!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the data vector of a linear elastic model
!
! SetData is the inverse of GetData: it sets the parameters of the
! model from a vector, in the layout of the elasticity type. GetData
! gives the same vector back.
!
! - Isotropic: [K, G] sets the bulk and shear modulus.
! - Anisotropic: 21 values fill the upper triangle of C, row by row,
!   and the lower triangle by symmetry.
! - Orthotropic: 9 values: Ex, Ey, Ez, nuXY, nuXZ, nuYZ, Gxy, Gxz, Gyz.
!
! The tests check the round trip SetData then GetData for each type,
! and a few entries of C or invC.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: DATA(2), shearModulus, lambda
  INTEGER(I4B) :: tsize

  CALL obj%SetElasticityType(TypeElasticityOpt%isotropic)
  CALL obj%SetData([2.0_DFP, 0.75_DFP])

  CALL obj%GetElasticParam(shearModulus=shearModulus, lambda=lambda)
  CALL OK(ABS(shearModulus - 0.75_DFP) .LT. tol .AND. &
          ABS(lambda - 1.5_DFP) .LT. tol, "isotropic: G and lambda")

  CALL obj%GetData(DATA=DATA, tsize=tsize)
  CALL OK(tsize .EQ. 2 .AND. ALL(DATA .EQ. [2.0_DFP, 0.75_DFP]), &
          "isotropic: round trip")
END BLOCK

! Test 2: anisotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: data0(21), DATA(21), C(6, 6)
  INTEGER(I4B) :: tsize, ii, nrow, ncol

  data0 = [(REAL(ii, DFP), ii=1, 21)]

  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  CALL obj%SetData(data0)

  CALL obj%GetData(DATA=DATA, tsize=tsize)
  CALL OK(tsize .EQ. 21 .AND. ALL(DATA .EQ. data0), &
          "anisotropic: round trip")

  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL OK(ALL(C .EQ. TRANSPOSE(C)), "anisotropic: C is symmetric")
  CALL OK(C(1, 2) .EQ. 2.0_DFP .AND. C(2, 2) .EQ. 7.0_DFP, &
          "anisotropic: C(1,2) and C(2,2)")
END BLOCK

! Test 3: orthotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: data0(9), DATA(9), invC(6, 6)
  INTEGER(I4B) :: tsize, nrow, ncol

  data0 = [100.0_DFP, 80.0_DFP, 60.0_DFP, 0.2_DFP, 0.25_DFP, 0.3_DFP, &
           30.0_DFP, 25.0_DFP, 20.0_DFP]

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL obj%SetData(data0)

  CALL obj%GetData(DATA=DATA, tsize=tsize)
  CALL OK(tsize .EQ. 9 .AND. ALL(DATA .EQ. data0), &
          "orthotropic: round trip")

  CALL obj%GetInvC(invC=invC, nrow=nrow, ncol=ncol)
  CALL OK(ABS(invC(1, 1) - 1.0_DFP / 100.0_DFP) .LT. tol .AND. &
          ABS(invC(2, 2) - 1.0_DFP / 80.0_DFP) .LT. tol .AND. &
          ABS(invC(1, 2) + 0.2_DFP / 100.0_DFP) .LT. tol, &
          "orthotropic: entries of invC")
END BLOCK
END PROGRAM main
