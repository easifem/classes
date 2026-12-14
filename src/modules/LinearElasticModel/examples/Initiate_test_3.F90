!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate an anisotropic model from given C and invC
!
! For a type other than isotropic, Initiate copies the matrices C and
! invC given by the user. It does not compute invC from C. Here C and
! invC are the 3D matrices of E = 2.5 and nu = 0.25, made with
! Get_3D_C_InvC.
!
! The tests check that:
!
! - the model is anisotropic,
! - GetC and GetInvC give back the given matrices.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE LinearElasticModelUtility, ONLY: Get_3D_C_InvC
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(LinearElasticModel_) :: obj
REAL(DFP) :: C0(6, 6), invC0(6, 6)

CALL e%SetQuietMode(math%yes)

CALL Get_3D_C_InvC(C=C0, invC=invC0, youngsModulus=2.5_DFP, &
                   nu=0.25_DFP)
CALL obj%Initiate(elasticityType=TypeElasticityOpt%anisotropic, &
                  C=C0, invC=invC0)

! Test 1: type
CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%anisotropic, &
        "anisotropic")

! Test 2: C and invC are copied
BLOCK
  REAL(DFP) :: C(6, 6), invC(6, 6)
  INTEGER(I4B) :: nrow, ncol
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL OK(ALL(ABS(C - C0) .LT. tol), "GetC gives the given C")
  CALL obj%GetInvC(invC=invC, nrow=nrow, ncol=ncol)
  CALL OK(ALL(ABS(invC - invC0) .LT. tol), &
          "GetInvC gives the given invC")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
