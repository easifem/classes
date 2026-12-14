!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Shape of a constant field (fieldType = constant)
!
! A constant field stores the data of one element only, and every
! element uses it. Shape and GetShape should return the shape of this
! data for any element number.
!
! This test checks the case globalElement > 1. See the proposed issue
! on obj_Shape in plans/results/AbstractMeshField.json.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableVector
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

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_) :: obj
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()

! A constant vector [1, 2] in all elements
CALL obj%Initiate( &
  name="constVec", fieldType=fieldopt%constant, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%constant, rank=fevaropt%vector, s=[nsd], mesh=amesh)

BLOCK
  TYPE(FEVariable_) :: fevar
  fevar = NodalVariable([1.0_DFP, 2.0_DFP], TypeFEVariableVector, &
                        TypeFEVariableConstant)
  CALL obj%Insert(globalElement=1, islocal=math%yes, fevar=fevar)
END BLOCK

! Test 1: GetShape of the last element is [nsd]
BLOCK
  INTEGER(I4B) :: s(4), tsize
  CALL obj%GetShape(globalElement=telements, islocal=math%yes, ans=s, &
                    tsize=tsize)
  CALL OK((tsize .EQ. 1) .AND. (s(1) .EQ. nsd), "GetShape (constant)")
END BLOCK

! Test 2: Shape of the last element is [nsd]
BLOCK
  INTEGER(I4B), ALLOCATABLE :: s(:)
  s = obj%Shape(globalElement=telements, islocal=math%yes)
  CALL OK((SIZE(s) .EQ. 1) .AND. (s(1) .EQ. nsd), "Shape (constant)")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
