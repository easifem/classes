!> author: Shion Shimizu
! date: 2026-12-23
! summary: Export a tensor field to a HDF5 file
!
! `Export` writes the datasets of the parent field and three integers:
! `IntR0/tensorType`, `IntR0/voigtForm` and `IntR0/voigtType`. The test
! opens the file again and reads them.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: StrainTypeVoigt
USE GlobalData, ONLY: SymTensor
USE GlobalData, ONLY: VoigtFormAxisymmetric
USE HDF5File_Class, ONLY: HDF5File_
USE TensorMeshField_Class, ONLY: TensorMeshField_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
CHARACTER(*), PARAMETER :: outfile = "./Export_test_1.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3

TYPE(HDF5File_) :: meshfile, hdf5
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

CALL obj%Initiate(name="strain", mesh=amesh, nips=nips, &
                  tensorType=SymTensor, voigtForm=VoigtFormAxisymmetric, &
                  engine=engineopt%native_serial, voigtType=StrainTypeVoigt)

CALL hdf5%Initiate(filename=outfile, mode="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group="/strain")
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=outfile, mode="READ")
CALL hdf5%OPEN()

! Test 1: the datasets of the parent field
CALL OK(hdf5%PathExists("/strain/IntR0/tSize") .AND. &
        hdf5%PathExists("/strain/RealR1/val"), &
        "Export: datasets of the parent field")

! Test 2: the tensor type, the Voigt form and the Voigt type
BLOCK
  INTEGER(I4B) :: tensorType, voigtForm, voigtType

  CALL hdf5%READ(dsetname="/strain/IntR0/tensorType", vals=tensorType)
  CALL hdf5%READ(dsetname="/strain/IntR0/voigtForm", vals=voigtForm)
  CALL hdf5%READ(dsetname="/strain/IntR0/voigtType", vals=voigtType)

  CALL OK(tensorType .EQ. SymTensor, "Export: IntR0/tensorType")
  CALL OK(voigtForm .EQ. VoigtFormAxisymmetric, "Export: IntR0/voigtForm")
  CALL OK(voigtType .EQ. StrainTypeVoigt, "Export: IntR0/voigtType")
END BLOCK

CALL hdf5%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
