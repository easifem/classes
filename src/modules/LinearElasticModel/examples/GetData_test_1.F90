!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the data vector of a linear elastic model
!
! GetData writes the parameters of the model into a vector and returns
! the number of values in tsize.
!
! - Isotropic: [K, G]. With E = 2.6 and nu = 0.3, K = 13/6 and G = 1.
! - Anisotropic: the upper triangle of C, row by row, 21 values.
!   C is the 3D matrix of E = 2.5 and nu = 0.25, so C(1,1) = 3,
!   C(1,2) = 1 and C(2,2) = 3. C(2,2) is value 7, as row 1 gives six
!   values.
!
! The tests check tsize and the values for each case.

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

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: DATA(21)
  INTEGER(I4B) :: tsize

  CALL obj%SetElasticParam(youngsModulus=2.6_DFP, poissonRatio=0.3_DFP)
  CALL obj%GetData(DATA=DATA, tsize=tsize)

  CALL OK(tsize .EQ. 2, "isotropic: tsize")
  CALL OK(ABS(DATA(1) - 13.0_DFP / 6.0_DFP) .LT. tol, "isotropic: K")
  CALL OK(ABS(DATA(2) - 1.0_DFP) .LT. tol, "isotropic: G")
END BLOCK

! Test 2: anisotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: DATA(21), C0(6, 6), invC0(6, 6), props(21)
  INTEGER(I4B) :: tsize, ii, jj, kk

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
  CALL obj%GetData(DATA=DATA, tsize=tsize)

  CALL OK(tsize .EQ. 21, "anisotropic: tsize")
  CALL OK(ABS(DATA(1) - 3.0_DFP) .LT. tol, "anisotropic: C(1,1)")
  CALL OK(ABS(DATA(2) - 1.0_DFP) .LT. tol, "anisotropic: C(1,2)")
  CALL OK(ABS(DATA(7) - 3.0_DFP) .LT. tol, "anisotropic: C(2,2)")
END BLOCK
END PROGRAM main
