!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate an isotropic 3D linear elastic model
!
! The model is isotropic, with Young's modulus E = 2.5 and Poisson's
! ratio nu = 0.25. These values give round numbers: shear modulus
! G = 1, Lame parameter lambda = 1. The 3D elasticity matrix C is
! 6 by 6 with C(1,1) = lambda + 2G = 3, C(1,2) = lambda = 1 and
! C(4,4) = G = 1.
!
! The tests check that, after Initiate:
!
! - the model is initiated and isotropic,
! - GetParam gives nu, G, E, lambda and nc = 6,
! - GetC gives the 3D matrix.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(LinearElasticModel_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                  youngsModulus=2.5_DFP, poissonRatio=0.25_DFP)

! Test 1: status and type
CALL OK(obj%isInitiated(), "isInitiated")
CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%isotropic, &
        "isotropic")
CALL OK(.NOT. obj%isPlaneStress() .AND. .NOT. obj%isPlaneStrain(), &
        "3D model")

! Test 2: elastic parameters
BLOCK
  REAL(DFP) :: nu, G, youngsModulus, lambda
  INTEGER(I4B) :: nc
  CALL obj%GetParam(nu=nu, G=G, youngsModulus=youngsModulus, &
                    lambda=lambda, nc=nc)
  CALL OK(ABS(nu - 0.25_DFP) .LT. tol, "nu")
  CALL OK(ABS(G - 1.0_DFP) .LT. tol, "G")
  CALL OK(ABS(youngsModulus - 2.5_DFP) .LT. tol, "E")
  CALL OK(ABS(lambda - 1.0_DFP) .LT. tol, "lambda")
  CALL OK(nc .EQ. 6, "nc = 6")
END BLOCK

! Test 3: 3D elasticity matrix
BLOCK
  REAL(DFP) :: C(6, 6)
  INTEGER(I4B) :: nrow, ncol
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 6, "C is 6 by 6")
  CALL OK(ABS(C(1, 1) - 3.0_DFP) .LT. tol, "C(1,1)")
  CALL OK(ABS(C(1, 2) - 1.0_DFP) .LT. tol, "C(1,2)")
  CALL OK(ABS(C(4, 4) - 1.0_DFP) .LT. tol, "C(4,4)")
  CALL OK(ABS(C(1, 4)) .LT. tol, "C(1,4)")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
