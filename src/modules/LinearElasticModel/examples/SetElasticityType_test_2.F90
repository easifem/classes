!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Anisotropic model from a given C
!
! An anisotropic model has 21 parameters, the upper triangle of C row
! by row. Here C is the 3D matrix of E = 2.5 and nu = 0.25, made with
! Get_3D_C_InvC. The model computes its compliance from C.
!
! The tests check that:
!
! - the model is anisotropic,
! - GetC gives back the given C, and GetInvC gives its inverse.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModelUtility, ONLY: Get_3D_C_InvC
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(LinearElasticModel_) :: obj
REAL(DFP) :: C0(6, 6), invC0(6, 6), props(21)
INTEGER(I4B) :: ii, jj, kk

CALL e%SetQuietMode(math%yes)

CALL Get_3D_C_InvC(C=C0, invC=invC0, youngsModulus=2.5_DFP, &
                   nu=0.25_DFP)
kk = 0
DO ii = 1, 6
  DO jj = ii, 6
    kk = kk + 1
    props(kk) = C0(ii, jj)
  END DO
END DO

CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
CALL obj%SetDefaultProps(props=props)

! Test 1: type
CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%anisotropic, &
        "anisotropic")

! Test 2: C and invC
BLOCK
  REAL(DFP) :: C(6, 6), invC(6, 6)
  INTEGER(I4B) :: nrow, ncol

  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL OK(ALL(ABS(C - C0) .LT. tol), "GetC gives the given C")
  CALL obj%GetInvC(invC=invC, nrow=nrow, ncol=ncol)
  CALL OK(ALL(ABS(invC - invC0) .LT. tol), "GetInvC gives the inverse")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
