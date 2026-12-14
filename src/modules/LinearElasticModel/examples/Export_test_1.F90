!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export a linear elastic model to an HDF5 file
!
! Export writes the model into the group `group` of an open HDF5 file.
! For an isotropic model it writes name, elasticityType, isPlaneStrain,
! isPlaneStress, poissonRatio, youngsModulus, shearModulus, lambda,
! c, invC and stiffnessPower.
!
! The model is isotropic 3D with E = 2.5, nu = 0.25 and
! stiffnessPower = 2. The test writes Export_test_1.h5, reads the file
! back with HDF5File_ and checks:
!
! - the datasets exist,
! - youngsModulus, poissonRatio and stiffnessPower,
! - c is the 6 by 6 matrix with c(1,1) = 3.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE HDF5File_Class, ONLY: HDF5File_
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Export_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(LinearElasticModel_) :: obj
TYPE(HDF5File_) :: hdf5

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                  youngsModulus=2.5_DFP, poissonRatio=0.25_DFP, &
                  stiffnessPower=2.0_DFP)

CALL hdf5%Initiate(filename=filename, mode="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group="/model")
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=filename, mode="READ")
CALL hdf5%OPEN()

! Test 1: datasets exist
CALL OK(hdf5%PathExists("/model/name") .AND. &
        hdf5%PathExists("/model/elasticityType") .AND. &
        hdf5%PathExists("/model/isPlaneStrain") .AND. &
        hdf5%PathExists("/model/isPlaneStress"), "datasets exist")

! Test 2: scalars
BLOCK
  REAL(DFP) :: youngsModulus, poissonRatio, stiffnessPower
  CALL hdf5%READ(dsetname="/model/youngsModulus", vals=youngsModulus)
  CALL hdf5%READ(dsetname="/model/poissonRatio", vals=poissonRatio)
  CALL hdf5%READ(dsetname="/model/stiffnessPower", vals=stiffnessPower)
  CALL OK(ABS(youngsModulus - 2.5_DFP) .LT. tol, "youngsModulus")
  CALL OK(ABS(poissonRatio - 0.25_DFP) .LT. tol, "poissonRatio")
  CALL OK(ABS(stiffnessPower - 2.0_DFP) .LT. tol, "stiffnessPower")
END BLOCK

! Test 3: matrix c
BLOCK
  REAL(DFP), ALLOCATABLE :: c(:, :)
  CALL hdf5%READ(dsetname="/model/c", vals=c)
  CALL OK(ALL(SHAPE(c) .EQ. [6, 6]), "c is 6 by 6")
  CALL OK(ABS(c(1, 1) - 3.0_DFP) .LT. tol, "c(1,1)")
END BLOCK

CALL hdf5%DEALLOCATE()
CALL obj%DEALLOCATE()
END PROGRAM main
