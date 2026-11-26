!> author: Shion Shimizu
! date: 2026-11-26
! summary: Elastic compliance of the other elasticity types
!
! The tangent times the compliance is the identity. The anisotropic
! compliance is right also in SI units. There its determinant is far
! below the threshold of `Inv` of easifem base. A stiffness that is not
! positive definite gives zero.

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
REAL(DFP), PARAMETER :: cons(9) = [100.0_DFP, 50.0_DFP, 25.0_DFP, &
                                   0.2_DFP, 0.1_DFP, 0.3_DFP, &
                                   20.0_DFP, 10.0_DFP, 15.0_DFP]

CALL e%SetQuietMode(math%yes)

! Test 1: orthotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: Ce(6, 6), Se(6, 6)

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL obj%GetElasticTangent(props=cons, Ce=Ce)
  CALL obj%GetElasticCompliance(props=cons, invCe=Se)

  CALL OK(MAXVAL(ABS(MATMUL(Ce, Se) - Identity6())) .LT. tol, &
          "GetElasticCompliance: orthotropic")
  CALL OK(ABS(Se(1, 2) + 0.2_DFP / 100.0_DFP) .LT. tol .AND. &
          ABS(Se(5, 5) - math%one / 15.0_DFP) .LT. tol, &
          "GetElasticCompliance: orthotropic entries")
END BLOCK

! Test 2: transversely isotropic about x
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: Ce(6, 6), Se(6, 6)
  REAL(DFP), PARAMETER :: tprops(5) = [100.0_DFP, 40.0_DFP, 0.25_DFP, &
                                       0.2_DFP, 15.0_DFP]

  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=1)
  CALL obj%GetElasticTangent(props=tprops, Ce=Ce)
  CALL obj%GetElasticCompliance(props=tprops, invCe=Se)

  CALL OK(MAXVAL(ABS(MATMUL(Ce, Se) - Identity6())) .LT. tol, &
          "GetElasticCompliance: transversely isotropic")
END BLOCK

! Test 3: anisotropic in SI units
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: C(6, 6), Se(6, 6), props(21)

  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  C = 1.0E8_DFP * TestStiffness()
  props = UpperTriangle(C)
  CALL obj%GetElasticCompliance(props=props, invCe=Se)

  CALL OK(MAXVAL(ABS(MATMUL(C, Se) - Identity6())) .LT. tol, &
          "GetElasticCompliance: anisotropic")
END BLOCK

! Test 4: anisotropic, not positive definite
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: Se(6, 6)

  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  CALL obj%GetElasticCompliance( &
    props=UpperTriangle(IsotropicC(100.0_DFP, -10.0_DFP)), &
    invCe=Se)

  CALL OK(ALL(Se .EQ. math%zero), &
          "GetElasticCompliance: not positive definite")
END BLOCK

CONTAINS

! isotropic tangent of K and G, by GetElasticTangent of an isotropic model
FUNCTION IsotropicC(bulkModulus, shearModulus) RESULT(ans)
  REAL(DFP), INTENT(IN) :: bulkModulus, shearModulus
  REAL(DFP) :: ans(6, 6)
  TYPE(LinearElasticModel_) :: iso

  CALL iso%GetElasticTangent(props=[bulkModulus, shearModulus], Ce=ans)
END FUNCTION IsotropicC

! 6x6 identity
FUNCTION Identity6() RESULT(ans)
  REAL(DFP) :: ans(6, 6)
  INTEGER(I4B) :: ii

  ans = math%zero
  DO ii = 1, 6
    ans(ii, ii) = math%one
  END DO
END FUNCTION Identity6

! symmetric positive definite stiffness with every entry nonzero
FUNCTION TestStiffness() RESULT(ans)
  REAL(DFP) :: ans(6, 6)
  REAL(DFP) :: B(6, 6)
  INTEGER(I4B) :: ii, jj

  DO jj = 1, 6
    DO ii = 1, 6
      B(ii, jj) = REAL(MOD(3 * ii + 5 * jj, 7), DFP) / 7.0_DFP
    END DO
  END DO
  ans = 10.0_DFP * MATMUL(TRANSPOSE(B), B)
  DO ii = 1, 6
    ans(ii, ii) = ans(ii, ii) + 50.0_DFP
  END DO
END FUNCTION TestStiffness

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
