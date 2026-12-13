!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a linear elastic model
!
! DEALLOCATE resets all data of the model: the flags of the parents,
! the elastic parameters and the matrices.
!
! The tests check that, after DEALLOCATE:
!
! - the model is not initiated and not plane stress,
! - nu, G, E, lambda and stiffnessPower are zero, nc is 6,
! - the matrix C is zero.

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

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                  isPlaneStress=math%yes, youngsModulus=2.5_DFP, &
                  poissonRatio=0.25_DFP, stiffnessPower=2.0_DFP)
CALL obj%DEALLOCATE()

! Test 1: status
CALL OK(.NOT. obj%isInitiated(), "not initiated")
CALL OK(.NOT. obj%isPlaneStress(), "not plane stress")

! Test 2: parameters
BLOCK
  REAL(DFP) :: nu, G, youngsModulus, lambda, stiffnessPower
  INTEGER(I4B) :: nc
  CALL obj%GetParam(nu=nu, G=G, youngsModulus=youngsModulus, &
                    lambda=lambda, stiffnessPower=stiffnessPower, nc=nc)
  CALL OK(nu .EQ. 0.0_DFP .AND. G .EQ. 0.0_DFP .AND. &
          youngsModulus .EQ. 0.0_DFP .AND. lambda .EQ. 0.0_DFP, &
          "elastic parameters are zero")
  CALL OK(stiffnessPower .EQ. 0.0_DFP, "stiffnessPower is zero")
  CALL OK(nc .EQ. 6, "nc is 6")
END BLOCK

! Test 3: matrix
BLOCK
  REAL(DFP) :: C(6, 6)
  INTEGER(I4B) :: nrow, ncol
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL OK(ALL(C .EQ. 0.0_DFP), "C is zero")
END BLOCK

END PROGRAM main
