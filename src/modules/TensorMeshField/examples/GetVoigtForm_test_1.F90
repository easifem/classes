!> author: Shion Shimizu
! date: 2026-12-23
! summary: Voigt form of a field
!
! `GetVoigtForm` returns the Voigt form of `Initiate`. The test tries
! all eight `VoigtForm` constants. A new field has the default,
! `VoigtForm3D`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: SymTensor
USE GlobalData, ONLY: VoigtForm3D
USE GlobalData, ONLY: VoigtFormAxisymmetric
USE GlobalData, ONLY: VoigtFormPlaneStrain
USE GlobalData, ONLY: VoigtFormPlaneStrainFull
USE GlobalData, ONLY: VoigtFormPlaneStress
USE GlobalData, ONLY: VoigtFormPlaneStressFull
USE GlobalData, ONLY: VoigtFormUniaxialStrain
USE GlobalData, ONLY: VoigtFormUniaxialStrainFull
USE HDF5File_Class, ONLY: HDF5File_
USE TensorMeshField_Class, ONLY: TensorMeshField_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3
INTEGER(I4B), PARAMETER :: forms(8) = [ &
                           VoigtForm3D, VoigtFormPlaneStrain, &
                           VoigtFormPlaneStress, VoigtFormAxisymmetric, &
                           VoigtFormUniaxialStrain, &
                           VoigtFormPlaneStrainFull, &
                           VoigtFormUniaxialStrainFull, &
                           VoigtFormPlaneStressFull]

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_), TARGET :: amesh
TYPE(TensorMeshField_) :: obj
INTEGER(I4B), ALLOCATABLE :: nips(:)
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()
ALLOCATE (nips(telements))
nips = nq

! Test 1: the default
CALL OK(obj%GetVoigtForm() .EQ. VoigtForm3D, "GetVoigtForm: default")

! Test 2: every Voigt form
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

  isok = .TRUE.
  DO ii = 1, SIZE(forms)
    CALL obj%Initiate(name="stress", mesh=amesh, nips=nips, &
                      tensorType=SymTensor, voigtForm=forms(ii), &
                      engine=engineopt%native_serial)
    isok = isok .AND. obj%GetVoigtForm() .EQ. forms(ii)
  END DO
  CALL OK(isok, "GetVoigtForm: every VoigtForm constant")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
