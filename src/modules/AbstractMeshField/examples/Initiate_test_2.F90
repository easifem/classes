!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Initiate a mesh field by copying another mesh field
!
! Initiate(obj2=...) copies all the data of obj2 into obj. The mesh
! pointer of obj points to the mesh of obj2. A later change in obj2
! does not change obj.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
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
TYPE(FEMesh_), TARGET :: amesh
TYPE(MeshField_) :: obj, obj2
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()

CALL obj2%Initiate( &
  name="scalarMeshField", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%constant, rank=fevaropt%scalar, s=[1], mesh=amesh)

BLOCK
  TYPE(FEVariable_) :: fevar
  INTEGER(I4B) :: iel
  DO iel = 1, telements
    fevar = NodalVariable(REAL(iel, DFP), TypeFEVariableScalar, &
                          TypeFEVariableConstant)
    CALL obj2%Insert(globalElement=iel, islocal=math%yes, fevar=fevar)
  END DO
END BLOCK

CALL obj%Initiate(obj2=obj2)

! Test 1: options are copied
BLOCK
  CALL OK(obj%IsInitiated(), "IsInitiated")
  CALL OK(obj%GetTotalElements() .EQ. telements, "GetTotalElements")
  CALL OK(obj%GetRank() .EQ. obj2%GetRank(), "GetRank")
  CALL OK(obj%GetVarType() .EQ. obj2%GetVarType(), "GetVarType")
  CALL OK(obj%GetTotalShape() .EQ. obj2%GetTotalShape(), &
          "GetTotalShape")
END BLOCK

! Test 2: GetMeshPointer returns the mesh of obj2
BLOCK
  CLASS(AbstractMesh_), POINTER :: meshptr
  meshptr => obj%GetMeshPointer()
  CALL OK(ASSOCIATED(meshptr, amesh), "GetMeshPointer")
  NULLIFY (meshptr)
END BLOCK

! Test 3: values are copied
BLOCK
  TYPE(FEVariable_) :: found
  INTEGER(I4B) :: iel
  LOGICAL(LGT) :: isok
  isok = .TRUE.
  DO iel = 1, telements
    CALL obj%Get(globalElement=iel, islocal=math%yes, fevar=found)
    isok = isok .AND. (ABS(found%val(1) - REAL(iel, DFP)) .LT. tol)
  END DO
  CALL OK(isok, "copied values")
END BLOCK

! Test 4: the copy is deep, a change in obj2 does not change obj
BLOCK
  TYPE(FEVariable_) :: fevar, found
  fevar = NodalVariable(-1.0_DFP, TypeFEVariableScalar, &
                        TypeFEVariableConstant)
  CALL obj2%Set(globalElement=1, islocal=math%yes, fevar=fevar)
  CALL obj%Get(globalElement=1, islocal=math%yes, fevar=found)
  CALL OK(ABS(found%val(1) - 1.0_DFP) .LT. tol, "deep copy")
END BLOCK

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
