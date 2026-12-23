!> author: Shion Shimizu
! date: 2026-12-23
! summary: Deallocate a tensor field
!
! `DEALLOCATE` releases the field. It resets the tensor type, the Voigt
! form and the Voigt type to their defaults. The field has no rows.
! `Initiate` works again afterwards.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: GeneralTensor
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: StrainTypeVoigt
USE GlobalData, ONLY: StressTypeVoigt
USE GlobalData, ONLY: SymTensor
USE GlobalData, ONLY: VoigtForm3D
USE GlobalData, ONLY: VoigtFormPlaneStress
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

CALL obj%Initiate(name="defGrad", mesh=amesh, nips=nips, &
                  tensorType=GeneralTensor, voigtForm=VoigtFormPlaneStress, &
                  engine=engineopt%native_serial, voigtType=StrainTypeVoigt)
CALL obj%DEALLOCATE()

! Test 1: the field is released
CALL OK(.NOT. obj%IsInitiated(), "Deallocate: the field is released")

! Test 2: default tensor type, no rows and no active rows
BLOCK
  INTEGER(I4B) :: rows(9), tsize

  CALL OK(obj%GetTensorType() .EQ. SymTensor .AND. &
          obj%GetVoigtForm() .EQ. VoigtForm3D .AND. &
          obj%GetVoigtType() .EQ. StressTypeVoigt, &
          "Deallocate: default tensor type, Voigt form, Voigt type")

  CALL obj%GetActiveComponents_(ans=rows, tsize=tsize)
  CALL OK(obj%GetTotalComponents() .EQ. 0 .AND. tsize .EQ. 0, &
          "Deallocate: no rows, no active rows")
END BLOCK

! Test 3: initiate again
CALL obj%Initiate(name="stress", mesh=amesh, nips=nips, &
                  tensorType=SymTensor, voigtForm=VoigtForm3D, &
                  engine=engineopt%native_serial)
CALL OK(obj%IsInitiated() .AND. obj%GetTotalComponents() .EQ. 6, &
        "Deallocate: initiate again")

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
