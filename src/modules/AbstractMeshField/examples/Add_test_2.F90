!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Add a scaled FEVariable to a constant field
!
! A constant field (fieldType = constant) stores the data of one
! element only. Add(scale, fevar) should update this data once.
!
! This test checks Add on a constant field. See the proposed issue on
! obj_Add2 in plans/results/AbstractMeshField.json.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableScalar
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE FEVariable_Method, ONLY: NodalVariable
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_) :: obj
TYPE(FEVariable_) :: fevar

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)

CALL obj%Initiate( &
  name="constField", fieldType=fieldopt%constant, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%constant, rank=fevaropt%scalar, s=[1], mesh=amesh)

fevar = NodalVariable(1.0_DFP, TypeFEVariableScalar, &
                      TypeFEVariableConstant)
CALL obj%Insert(fevar=fevar)

! Test 1: Add(globalElement, ...) on a constant field, 1 + 2 * 1 = 3
BLOCK
  TYPE(FEVariable_) :: found
  CALL obj%Add(globalElement=5, islocal=math%yes, scale=2.0_DFP, &
               fevar=fevar)
  CALL obj%Get(globalElement=1, islocal=math%yes, fevar=found)
  CALL OK(ABS(found%val(1) - 3.0_DFP) .LT. tol, &
          "Add(globalElement) on constant field")
END BLOCK

! Test 2: Add(scale, fevar) on a constant field adds once, 3 + 1 = 4
BLOCK
  TYPE(FEVariable_) :: found
  CALL obj%Add(scale=1.0_DFP, fevar=fevar)
  CALL obj%Get(globalElement=1, islocal=math%yes, fevar=found)
  CALL OK(ABS(found%val(1) - 4.0_DFP) .LT. tol, &
          "Add(scale, fevar) on constant field")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
