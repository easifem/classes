!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: UpdateData of a linear elastic model
!
! A linear elastic model has no state that changes with the load, so
! UpdateData does the same as GetData: it writes the data vector and
! its size. The model is isotropic with E = 2.6 and nu = 0.3, so
! lambda = 1.5 and G = 1.
!
! The tests check that UpdateData gives the same tsize and values as
! GetData.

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
REAL(DFP) :: data1(2), data2(2)
INTEGER(I4B) :: tsize1, tsize2

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                  youngsModulus=2.6_DFP, poissonRatio=0.3_DFP)

CALL obj%GetData(DATA=data1, tsize=tsize1)
CALL obj%UpdateData(DATA=data2, tsize=tsize2)

! Test 1: same size
CALL OK(tsize2 .EQ. tsize1 .AND. tsize2 .EQ. 2, "tsize")

! Test 2: same values
CALL OK(ALL(data2 .EQ. data1), "values")

CALL obj%DEALLOCATE()
END PROGRAM main
