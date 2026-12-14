!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Initiate a mesh field from arguments and fill it by Insert
!
! Initiate(name, fieldType, engine, defineOn, varType, rank, s, mesh)
! allocates the memory only. Insert(globalElement, islocal, fevar)
! fills one element. Elements are inserted in increasing order.
! Here every element stores one constant scalar value, the element
! number.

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
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()

CALL obj%Initiate( &
  name="scalarMeshField", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%constant, rank=fevaropt%scalar, s=[1], mesh=amesh)

! Test 1: options are stored, one entry per element
BLOCK
  CALL OK(obj%IsInitiated(), "IsInitiated")
  CALL OK(obj%GetTotalElements() .EQ. telements, "GetTotalElements")
  CALL OK(obj%GetRank() .EQ. fevaropt%scalar, "GetRank")
  CALL OK(obj%GetVarType() .EQ. fevaropt%constant, "GetVarType")
  CALL OK(obj%GetDefineOn() .EQ. fevaropt%nodal, "GetDefineOn")
  CALL OK(obj%GetTotalShape() .EQ. 1, "GetTotalShape")
END BLOCK

! Test 2: Insert element by element, then Get returns the values
BLOCK
  TYPE(FEVariable_) :: fevar, found
  INTEGER(I4B) :: iel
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

! Test 3: GetConstantScalarField_ returns the scalar of an element
BLOCK
  REAL(DFP) :: aval
  INTEGER(I4B) :: iel
  LOGICAL(LGT) :: isok

  isok = .TRUE.
  DO iel = 1, telements
    CALL obj%GetConstantScalarField_(globalElement=iel, ans=aval, &
                                     islocal=math%yes)
    isok = isok .AND. (ABS(aval - REAL(iel, DFP)) .LT. tol)
  END DO
  CALL OK(isok, "GetConstantScalarField_")
END BLOCK

! Test 4: GetShape of a constant scalar is [1]
BLOCK
  INTEGER(I4B) :: s(4), tsize
  CALL obj%GetShape(globalElement=1, islocal=math%yes, ans=s, &
                    tsize=tsize)
  CALL OK((tsize .EQ. 1) .AND. (s(1) .EQ. 1), "GetShape")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
