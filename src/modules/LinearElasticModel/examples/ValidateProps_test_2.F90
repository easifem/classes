!> author: Shion Shimizu
! date: 2026-11-26
! summary: Check the parameters of a point, the other types
!
! Transversely isotropic: the check of its orthotropic constants.
! Anisotropic: a positive definite tangent. The model refuses an unknown
! type.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: transversely isotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  LOGICAL(LGT) :: isok(2)

  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=3)
  CALL obj%ValidateProps(props=[100.0_DFP, 40.0_DFP, 0.25_DFP, 0.2_DFP, &
                                15.0_DFP], isok=isok(1))
  ! nu_p = 1.2 gives 1 - nu_p**2 < 0 in the plane
  CALL obj%ValidateProps(props=[100.0_DFP, 40.0_DFP, 1.2_DFP, 0.2_DFP, &
                                15.0_DFP], isok=isok(2))
  CALL OK(isok(1), "ValidateProps: transversely isotropic")
  CALL OK(.NOT. isok(2), &
          "ValidateProps: transversely isotropic, nu_p too large")
END BLOCK

! Test 2: anisotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  CALL obj%ValidateProps( &
    props=UpperTriangle(IsotropicC(100.0_DFP, 60.0_DFP)), &
    isok=isok, msg=msg)
  CALL OK(isok, "ValidateProps: anisotropic")

  CALL obj%ValidateProps( &
    props=UpperTriangle(IsotropicC(100.0_DFP, -10.0_DFP)), &
    isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "positive definite") .GT. 0, &
          "ValidateProps: anisotropic, not positive definite")
END BLOCK

! Test 3: unknown type
BLOCK
  TYPE(LinearElasticModel_) :: obj
  LOGICAL(LGT) :: isok

  CALL obj%SetElasticityType(99)
  CALL obj%ValidateProps(props=[100.0_DFP, 60.0_DFP], isok=isok)
  CALL OK(.NOT. isok, "ValidateProps: unknown type")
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
