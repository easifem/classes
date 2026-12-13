!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the parameters of a linear elastic model
!
! SetParam writes the given values into the model as they are. It does
! not check them and does not recompute the other parameters or the
! matrices. GetParam reads them back.
!
! The tests check that:
!
! - each scalar set by SetParam is returned by GetParam,
! - with nc = 3, SetParam copies only the 3 by 3 block of C, and
!   GetParam returns that block,
! - a value that is not passed keeps its old value.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinearElasticModel_) :: obj
REAL(DFP) :: C0(6, 6)
INTEGER(I4B) :: ii, jj

CALL e%SetQuietMode(math%yes)

DO jj = 1, 6
  DO ii = 1, 6
    C0(ii, jj) = REAL(10 * ii + jj, DFP)
  END DO
END DO

CALL obj%SetParam(elasticityType=TypeElasticityOpt%orthotropic, &
                  nu=0.2_DFP, G=3.0_DFP, youngsModulus=7.0_DFP, &
                  lambda=4.0_DFP, stiffnessPower=1.5_DFP, nc=3_I4B, &
                  C=C0)

! Test 1: scalars
BLOCK
  INTEGER(I4B) :: elasticityType, nc
  REAL(DFP) :: nu, G, youngsModulus, lambda, stiffnessPower
  CALL obj%GetParam(elasticityType=elasticityType, nu=nu, G=G, &
                    youngsModulus=youngsModulus, lambda=lambda, &
                    stiffnessPower=stiffnessPower, nc=nc)
  CALL OK(elasticityType .EQ. TypeElasticityOpt%orthotropic, &
          "elasticityType")
  CALL OK(nu .EQ. 0.2_DFP .AND. G .EQ. 3.0_DFP, "nu and G")
  CALL OK(youngsModulus .EQ. 7.0_DFP .AND. lambda .EQ. 4.0_DFP, &
          "E and lambda")
  CALL OK(stiffnessPower .EQ. 1.5_DFP, "stiffnessPower")
  CALL OK(nc .EQ. 3, "nc")
END BLOCK

! Test 2: only the 3 by 3 block of C is copied
BLOCK
  REAL(DFP) :: C(6, 6)
  C = -1.0_DFP
  CALL obj%GetParam(C=C)
  CALL OK(ALL(C(1:3, 1:3) .EQ. C0(1:3, 1:3)), "C block")
  CALL OK(ALL(C(4:6, :) .EQ. -1.0_DFP), "rest of C untouched")
END BLOCK

! Test 3: a value not passed keeps its old value
BLOCK
  REAL(DFP) :: nu, G
  CALL obj%SetParam(G=5.0_DFP)
  CALL obj%GetParam(nu=nu, G=G)
  CALL OK(G .EQ. 5.0_DFP .AND. nu .EQ. 0.2_DFP, "partial update")
END BLOCK

END PROGRAM main
