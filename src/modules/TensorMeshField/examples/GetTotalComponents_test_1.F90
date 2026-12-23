!> author: Shion Shimizu
! date: 2026-12-23
! summary: Number of rows of a field
!
! `GetTotalComponents` returns 6 for `SymTensor` and 9 for
! `GeneralTensor`. It returns 0 for a field without a tensor type. Two
! examples are a new field and a field built by an inherited
! `Initiate`.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: GeneralTensor
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: SymTensor
USE GlobalData, ONLY: VoigtFormPlaneStrain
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

! Test 1: a field that is not initiated
CALL OK(obj%GetTotalComponents() .EQ. 0, "GetTotalComponents: default")

! Test 2: a symmetric tensor
CALL obj%Initiate(name="stress", mesh=amesh, nips=nips, &
                  tensorType=SymTensor, voigtForm=VoigtFormPlaneStrain, &
                  engine=engineopt%native_serial)
CALL OK(obj%GetTotalComponents() .EQ. 6, "GetTotalComponents: SymTensor")

! Test 3: a general tensor
CALL obj%Initiate(name="defGrad", mesh=amesh, nips=nips, &
                  tensorType=GeneralTensor, &
                  voigtForm=VoigtFormPlaneStrain, &
                  engine=engineopt%native_serial)
CALL OK(obj%GetTotalComponents() .EQ. 9, &
        "GetTotalComponents: GeneralTensor")

! Test 4: an inherited Initiate gives no tensor type
BLOCK
  INTEGER(I4B), ALLOCATABLE :: elemShape(:, :)

  ALLOCATE (elemShape(2, telements))
  elemShape(1, :) = 4
  elemShape(2, :) = nq
  CALL obj%Initiate(name="plain", fieldType=fieldopt%normal, &
                    engine=engineopt%native_serial, &
                    defineOn=fevaropt%quadrature, varType=fevaropt%space, &
                    RANK=fevaropt%vector, elemShape=elemShape, mesh=amesh)
  CALL OK(obj%IsInitiated() .AND. obj%GetTotalComponents() .EQ. 0, &
          "GetTotalComponents: inherited Initiate")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
