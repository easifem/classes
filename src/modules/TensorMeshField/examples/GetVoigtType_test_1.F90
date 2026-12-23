!> author: Shion Shimizu
! date: 2026-12-23
! summary: Voigt type of a field
!
! `GetVoigtType` returns `StressTypeVoigt` by default. It returns the
! Voigt type of `Initiate` when there is one.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: StrainTypeVoigt
USE GlobalData, ONLY: StressTypeVoigt
USE GlobalData, ONLY: SymTensor
USE GlobalData, ONLY: VoigtForm3D
USE HDF5File_Class, ONLY: HDF5File_
USE TensorMeshField_Class, ONLY: TensorMeshField_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3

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

! Test 1: without voigtType
CALL obj%Initiate(name="stress", mesh=amesh, nips=nips, &
                  tensorType=SymTensor, voigtForm=VoigtForm3D, &
                  engine=engineopt%native_serial)
CALL OK(obj%GetVoigtType() .EQ. StressTypeVoigt, &
        "GetVoigtType: StressTypeVoigt by default")

! Test 2: with voigtType
CALL obj%Initiate(name="strain", mesh=amesh, nips=nips, &
                  tensorType=SymTensor, voigtForm=VoigtForm3D, &
                  engine=engineopt%native_serial, voigtType=StrainTypeVoigt)
CALL OK(obj%GetVoigtType() .EQ. StrainTypeVoigt, &
        "GetVoigtType: StrainTypeVoigt")

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
