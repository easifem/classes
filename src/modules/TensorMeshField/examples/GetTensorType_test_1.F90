!> author: Shion Shimizu
! date: 2026-12-23
! summary: Tensor type of a field
!
! `GetTensorType` returns the tensor type of `Initiate`, `SymTensor` or
! `GeneralTensor`. A new field has the default, `SymTensor`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: GeneralTensor
USE GlobalData, ONLY: I4B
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

! Test 1: the default
CALL OK(obj%GetTensorType() .EQ. SymTensor, "GetTensorType: default")

! Test 2: a general tensor
CALL obj%Initiate(name="defGrad", mesh=amesh, nips=nips, &
                  tensorType=GeneralTensor, voigtForm=VoigtForm3D, &
                  engine=engineopt%native_serial)
CALL OK(obj%GetTensorType() .EQ. GeneralTensor, &
        "GetTensorType: GeneralTensor")

! Test 3: initiate again with a symmetric tensor
CALL obj%Initiate(name="stress", mesh=amesh, nips=nips, &
                  tensorType=SymTensor, voigtForm=VoigtForm3D, &
                  engine=engineopt%native_serial)
CALL OK(obj%GetTensorType() .EQ. SymTensor, "GetTensorType: SymTensor")

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
