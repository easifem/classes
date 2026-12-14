!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a linear elastic model
!
! DEALLOCATE resets the data of the model: the flags of the parents and
! the default parameters.
!
! The tests check that, after DEALLOCATE:
!
! - the model is not initiated and not plane stress,
! - the model has no default parameters, and GetData writes nothing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

TYPE(LinearElasticModel_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetElasticParam(youngsModulus=2.5_DFP, poissonRatio=0.25_DFP)
CALL obj%SetPlaneStress(math%yes)

CALL obj%DEALLOCATE()

! Test 1: status
CALL OK(.NOT. obj%isInitiated(), "not initiated")
CALL OK(.NOT. obj%isPlaneStress(), "not plane stress")

! Test 2: parameters
BLOCK
  REAL(DFP) :: DATA(2)
  INTEGER(I4B) :: tsize

  CALL OK(SIZE(obj%GetDefaultProps()) .EQ. 0, "no default parameters")
  CALL obj%GetData(DATA=DATA, tsize=tsize)
  CALL OK(tsize .EQ. 0, "GetData writes nothing")
END BLOCK
END PROGRAM main
