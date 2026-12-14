!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a linear elastic model from a toml file
!
! ImportFromToml reads a toml table and calls Initiate. The file
! ImportFromToml_test_1.toml has two tables:
!
! - [iso]: isotropic, plane strain, E = 2.6, nu = 0.3,
!   stiffnessPower = 2. So lambda = 1.5 and G = 1.
! - [aniso]: anisotropic, 3D, C = 2 I and invC = I / 2.
!
! The test calls the file version (tomlName and filename), which reads
! the table and calls the type-bound ImportFromToml1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic plane strain
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: G, lambda, stiffnessPower
  INTEGER(I4B) :: nc

  CALL obj%ImportFromToml(tomlName="iso", filename=filename)
  CALL obj%GetParam(G=G, lambda=lambda, stiffnessPower=stiffnessPower, &
                    nc=nc)
  CALL OK(obj%isInitiated(), "iso: initiated")
  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%isotropic, &
          "iso: type")
  CALL OK(obj%isPlaneStrain() .AND. .NOT. obj%isPlaneStress(), &
          "iso: plane strain")
  CALL OK(nc .EQ. 3, "iso: nc = 3")
  CALL OK(ABS(G - 1.0_DFP) .LT. tol .AND. &
          ABS(lambda - 1.5_DFP) .LT. tol, "iso: G and lambda")
  CALL OK(ABS(stiffnessPower - 2.0_DFP) .LT. tol, &
          "iso: stiffnessPower")
END BLOCK

! Test 2: anisotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: C(6, 6), invC(6, 6)
  INTEGER(I4B) :: nrow, ncol, ii
  LOGICAL :: isok

  CALL obj%ImportFromToml(tomlName="aniso", filename=filename)
  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%anisotropic, &
          "aniso: type")
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL obj%GetInvC(invC=invC, nrow=nrow, ncol=ncol)
  isok = nrow .EQ. 6
  DO ii = 1, 6
    isok = isok .AND. ABS(C(ii, ii) - 2.0_DFP) .LT. tol &
           .AND. ABS(invC(ii, ii) - 0.5_DFP) .LT. tol
  END DO
  CALL OK(isok, "aniso: C and invC")
END BLOCK

END PROGRAM main
