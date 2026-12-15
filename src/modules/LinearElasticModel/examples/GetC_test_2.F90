!> author: Shion Shimizu
! date: 2026-11-26
! summary: Elastic tangent of the default parameters, anisotropic
!
! 3D gives the 6x6 tangent and plane strain its part [11, 22, 12]. The
! stresses out of the plane are zero in plane stress. So its tangent is
! the inverse of the part [11, 22, 12] of the 3D compliance.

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
INTEGER(I4B), PARAMETER :: inPlane(3) = [1, 2, 4]

CALL e%SetQuietMode(math%yes)

! Test 1: 3D
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: C(6, 6)
  INTEGER(I4B) :: nrow, ncol

  CALL SetAnisotropic(obj)
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)

  CALL OK(ALL([nrow, ncol] .EQ. 6), "GetC: anisotropic, 6x6 in 3D")
  CALL OK(MAXVAL(ABS(C - TestStiffness())) .LT. tol, &
          "GetC: anisotropic, 3D")
END BLOCK

! Test 2: plane strain
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: C(6, 6), C6(6, 6)
  INTEGER(I4B) :: nrow, ncol

  CALL SetAnisotropic(obj)
  CALL obj%SetPlaneStrain(.TRUE.)
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  C6 = TestStiffness()

  CALL OK(ALL([nrow, ncol] .EQ. 3) .AND. &
          MAXVAL(ABS(C(1:3, 1:3) - C6(inPlane, inPlane))) .LT. tol, &
          "GetC: anisotropic, plane strain")
END BLOCK

! Test 3: plane stress
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: C(6, 6), S(6, 6), I3(3, 3)
  INTEGER(I4B) :: nrow, ncol

  CALL SetAnisotropic(obj)
  CALL obj%SetPlaneStress(.TRUE.)
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL obj%GetElasticCompliance(props=obj%GetDefaultProps(), invCe=S)
  I3 = math%zero
  I3(1, 1) = math%one
  I3(2, 2) = math%one
  I3(3, 3) = math%one

  CALL OK(ALL([nrow, ncol] .EQ. 3) .AND. &
          MAXVAL(ABS(MATMUL(C(1:3, 1:3), S(inPlane, inPlane)) - I3)) &
          .LT. tol, "GetC: anisotropic, plane stress")
END BLOCK

CONTAINS

! anisotropic model with the default parameters of TestStiffness
SUBROUTINE SetAnisotropic(obj)
  TYPE(LinearElasticModel_), INTENT(INOUT) :: obj
  REAL(DFP) :: C(6, 6), props(21)
  INTEGER(I4B) :: ii, jj, kk

  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  C = TestStiffness()
  kk = 0
  DO ii = 1, 6
    DO jj = ii, 6
      kk = kk + 1
      props(kk) = C(ii, jj)
    END DO
  END DO
  CALL obj%SetDefaultProps(props)
END SUBROUTINE SetAnisotropic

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

END PROGRAM main
