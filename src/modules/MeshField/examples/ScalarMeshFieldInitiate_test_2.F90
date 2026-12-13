!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Initiate a constant scalar mesh field
!
! ScalarMeshFieldInitiate with varType = constant stores one value in
! each element, whatever the value of nns. The shape of the data in an
! element is [1].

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
USE MeshField_Class, ONLY: ScalarMeshFieldInitiate
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: &
  filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_) :: obj
INTEGER(I4B) :: nns, telements, iel

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)

nns = amesh%GetMaxNNE()
telements = amesh%GetTotalElements()

CALL ScalarMeshFieldInitiate( &
  obj=obj, name="constScalar", fieldType=fieldopt%normal, &
  varType=fevaropt%constant, engine=engineopt%native_serial, &
  defineOn=fevaropt%nodal, nns=nns, mesh=amesh)

! Test 1: the field is a constant scalar
BLOCK
  CALL OK(obj%IsInitiated(), "IsInitiated")
  CALL OK(obj%GetRank() .EQ. fevaropt%scalar, "GetRank")
  CALL OK(obj%GetVarType() .EQ. fevaropt%constant, "GetVarType")
END BLOCK

! Test 2: one value in each element, nns is ignored
BLOCK
  CALL OK(obj%GetTotalShape() .EQ. 1, "GetTotalShape")
  CALL OK(obj%GetMaxNNE() .EQ. 1, "GetMaxNNE")
END BLOCK

! Test 3: insert and get back one value in each element
BLOCK
  TYPE(FEVariable_) :: fevar, found
  LOGICAL(LGT) :: isok

  DO iel = 1, telements
    fevar = NodalVariable(REAL(iel, DFP), TypeFEVariableScalar, &
                          TypeFEVariableConstant)
    CALL obj%Insert(globalElement=iel, islocal=math%yes, fevar=fevar)
  END DO

  isok = .TRUE.
  DO iel = 1, telements
    CALL obj%Get(globalElement=iel, islocal=math%yes, fevar=found)
    isok = isok .AND. (found%len .EQ. 1)
    isok = isok .AND. (ABS(found%val(1) - REAL(iel, DFP)) .LT. tol)
  END DO
  CALL OK(isok, "Insert and Get")
END BLOCK

! Test 4: after Insert the shape of the data in an element is [1]
BLOCK
  INTEGER(I4B), ALLOCATABLE :: s(:)
  LOGICAL(LGT) :: isok

  s = obj%Shape(globalElement=1, islocal=math%yes)
  isok = (SIZE(s) .EQ. 1)
  IF (isok) isok = s(1) .EQ. 1
  CALL OK(isok, "Shape")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
