!> author: Shion Shimizu
! date: 2026-12-18
! summary: STTensorMeshFieldInitiate with varType time
!
! A time variable has no space nodes. For varType = time the data in
! each element has the shape (dim1, dim2, nnt), as in
! TensorMeshFieldGetShapeAndSize of AbstractMeshField_.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: TypeFEVariableMatrix
USE BaseType, ONLY: TypeFEVariableTime
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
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
USE MeshField_Class, ONLY: STTensorMeshFieldInitiate
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: &
  filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nnt = 2, dim1 = 2, dim2 = 3
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_) :: obj
TYPE(FEVariable_) :: fevar, found
INTEGER(I4B) :: iel, telements, nns
INTEGER(I4B), ALLOCATABLE :: s(:)
REAL(DFP), ALLOCATABLE :: val(:, :, :)
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)

nns = amesh%GetMaxNNE()
telements = amesh%GetTotalElements()

CALL STTensorMeshFieldInitiate( &
  obj=obj, name="t", fieldType=fieldopt%normal, &
  varType=fevaropt%time, engine=engineopt%native_serial, &
  defineOn=fevaropt%nodal, dim1=dim1, dim2=dim2, nns=nns, nnt=nnt, mesh=amesh)

CALL OK(obj%GetRank() .EQ. fevaropt%matrix, "GetRank")
CALL OK(obj%GetVarType() .EQ. fevaropt%time, "GetVarType")
CALL OK(obj%GetTotalShape() .EQ. 3, "GetTotalShape")

ALLOCATE (val(dim1, dim2, nnt))
DO iel = 1, telements
  val = REAL(iel, DFP)
  fevar = NodalVariable(val, TypeFEVariableMatrix, TypeFEVariableTime)
  CALL obj%Insert(globalElement=iel, islocal=math%yes, fevar=fevar)
END DO

isok = .TRUE.
DO iel = 1, telements
  CALL obj%Get(globalElement=iel, islocal=math%yes, fevar=found)
  isok = isok .AND. (found%len .EQ. dim1 * dim2 * nnt)
  IF (found%len .EQ. dim1 * dim2 * nnt) isok = isok .AND. &
    ALL(ABS(found%val(1:found%len) - REAL(iel, DFP)) .LT. tol)
END DO
CALL OK(isok, "Get")

s = obj%Shape(globalElement=1, islocal=math%yes)
isok = (SIZE(s) .EQ. 3) .AND. (s(1) .EQ. dim1) .AND. &
       (s(2) .EQ. dim2) .AND. (s(3) .EQ. nnt)
CALL OK(isok, "Shape")

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
