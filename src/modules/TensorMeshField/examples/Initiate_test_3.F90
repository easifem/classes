!> author: Shion Shimizu
! date: 2026-12-23
! summary: Copy a tensor field, and copy a plain mesh field
!
! A copy of a tensor field has the values and the tensor type of the
! original. A copy of a plain `MeshField_` has its values but no tensor
! type, so the number of rows is 0.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: StrainTypeVoigt
USE GlobalData, ONLY: StressTypeVoigt
USE GlobalData, ONLY: SymTensor
USE GlobalData, ONLY: VoigtForm3D
USE GlobalData, ONLY: VoigtFormPlaneStrain
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE TensorMeshField_Class, ONLY: TensorMeshField_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_), TARGET :: amesh
TYPE(TensorMeshField_) :: obj, copy
INTEGER(I4B), ALLOCATABLE :: nips(:)
INTEGER(I4B) :: telements, ii

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()
ALLOCATE (nips(telements))
nips = nq

CALL obj%Initiate(name="strain", mesh=amesh, nips=nips, &
                  tensorType=SymTensor, voigtForm=VoigtFormPlaneStrain, &
                  engine=engineopt%native_serial, voigtType=StrainTypeVoigt)
CALL obj%SetElementTensor(globalElement=1, islocal=math%yes, &
                          val=RESHAPE([(REAL(ii, DFP), ii=1, 6 * nq)], &
                                      [6, nq]))

! Test 1: a copy of a tensor field
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:, :, :), b(:, :, :)
  INTEGER(I4B) :: nrow, ncol, n

  CALL copy%Initiate(obj2=obj)

  CALL OK(copy%GetTensorType() .EQ. SymTensor .AND. &
          copy%GetVoigtForm() .EQ. VoigtFormPlaneStrain .AND. &
          copy%GetVoigtType() .EQ. StrainTypeVoigt .AND. &
          copy%GetTotalComponents() .EQ. 6, &
          "Initiate (copy): tensor type of the original")

  ALLOCATE (a(6, nq, telements), b(6, nq, telements))
  CALL obj%GetElementValue_(ans=a, nrow=nrow, ncol=ncol, n=n)
  CALL copy%GetElementValue_(ans=b, nrow=nrow, ncol=ncol, n=n)
  CALL OK(ALL(a .EQ. b) .AND. ANY(a .NE. math%zero), &
          "Initiate (copy): values of the original")
END BLOCK

! Test 2: a copy of a plain mesh field has no tensor type
BLOCK
  TYPE(MeshField_) :: plain
  INTEGER(I4B), ALLOCATABLE :: elemShape(:, :)

  ALLOCATE (elemShape(2, telements))
  elemShape(1, :) = 4
  elemShape(2, :) = nq
  CALL plain%Initiate(name="plain", fieldType=fieldopt%normal, &
                      engine=engineopt%native_serial, &
                      defineOn=fevaropt%quadrature, &
                      varType=fevaropt%space, RANK=fevaropt%vector, &
                      elemShape=elemShape, mesh=amesh)

  CALL copy%Initiate(obj2=plain)

  CALL OK(copy%GetTotalComponents() .EQ. 0, &
          "Initiate (copy of MeshField_): no rows")
  CALL OK(copy%GetTensorType() .EQ. SymTensor .AND. &
          copy%GetVoigtForm() .EQ. VoigtForm3D .AND. &
          copy%GetVoigtType() .EQ. StressTypeVoigt, &
          "Initiate (copy of MeshField_): default tensor type")
  CALL OK(copy%GetTotalElements() .EQ. telements, &
          "Initiate (copy of MeshField_): the field is copied")

  CALL plain%DEALLOCATE()
END BLOCK

CALL copy%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
