!> author: Shion Shimizu
! date: 2026-11-26
! summary: Reference moduli of the other elasticity types
!
! The Voigt averages of the tangent. For the constants of an isotropic
! material (E = 150, nu = 0.25) they are K = 100 and G = 60.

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

! Test 1: orthotropic constants of an isotropic material
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: KK, GG

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL obj%GetReferenceElasticParam( &
    props=[150.0_DFP, 150.0_DFP, 150.0_DFP, 0.25_DFP, 0.25_DFP, &
           0.25_DFP, 60.0_DFP, 60.0_DFP, 60.0_DFP], &
    bulkModulus=KK, shearModulus=GG)

  CALL OK(ABS(KK - 100.0_DFP) .LT. tol .AND. ABS(GG - 60.0_DFP) .LT. tol, &
          "GetReferenceElasticParam: orthotropic, isotropic material")
END BLOCK

! Test 2: anisotropic stiffness of an isotropic material
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: KK, GG

  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  CALL obj%GetReferenceElasticParam( &
    props=UpperTriangle(IsotropicC(100.0_DFP, 60.0_DFP)), &
    bulkModulus=KK, shearModulus=GG)

  CALL OK(ABS(KK - 100.0_DFP) .LT. tol .AND. ABS(GG - 60.0_DFP) .LT. tol, &
          "GetReferenceElasticParam: anisotropic, isotropic material")
END BLOCK

! Test 3: orthotropic, the Voigt averages of the tangent
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: KK, GG, C(6, 6)
  REAL(DFP), PARAMETER :: cons(9) = [100.0_DFP, 50.0_DFP, 25.0_DFP, &
                                     0.2_DFP, 0.1_DFP, 0.3_DFP, &
                                     20.0_DFP, 10.0_DFP, 15.0_DFP]

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL obj%GetElasticTangent(props=cons, Ce=C)
  CALL obj%GetReferenceElasticParam(props=cons, bulkModulus=KK, &
                                    shearModulus=GG)

  CALL OK(ABS(9.0_DFP * KK - (C(1, 1) + C(2, 2) + C(3, 3) + &
                              2.0_DFP * (C(1, 2) + C(2, 3) + C(1, 3)))) &
          .LT. tol, "GetReferenceElasticParam: bulk modulus")
  CALL OK(ABS(15.0_DFP * GG - (C(1, 1) + C(2, 2) + C(3, 3) - &
                               (C(1, 2) + C(2, 3) + C(1, 3)) + &
                               3.0_DFP * (C(4, 4) + C(5, 5) + C(6, 6)))) &
          .LT. tol, "GetReferenceElasticParam: shear modulus")
END BLOCK

CONTAINS

! isotropic tangent of K and G, by GetElasticTangent of an isotropic model
FUNCTION IsotropicC(bulkModulus, shearModulus) RESULT(ans)
  REAL(DFP), INTENT(IN) :: bulkModulus, shearModulus
  REAL(DFP) :: ans(6, 6)
  TYPE(LinearElasticModel_) :: iso

  CALL iso%GetElasticTangent(props=[bulkModulus, shearModulus], Ce=ans)
END FUNCTION IsotropicC

! upper triangle of a 6x6 matrix, row by row
FUNCTION UpperTriangle(C) RESULT(ans)
  REAL(DFP), INTENT(IN) :: C(6, 6)
  REAL(DFP) :: ans(21)
  INTEGER(I4B) :: ii, jj, kk

  kk = 0
  DO ii = 1, 6
    DO jj = ii, 6
      kk = kk + 1
      ans(kk) = C(ii, jj)
    END DO
  END DO
END FUNCTION UpperTriangle

END PROGRAM main
