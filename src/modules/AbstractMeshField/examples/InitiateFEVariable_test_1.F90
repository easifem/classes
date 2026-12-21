!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Prepare an FEVariable for Get_
!
! InitiateFEVariable gives fevar the rank, varType and defineOn of the
! mesh field, and space for its largest element. Then Get_ can read all
! elements into fevar without a first call to Get.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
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
INTEGER(I4B) :: telements, nns

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)

nns = amesh%GetMaxNNE()
telements = amesh%GetTotalElements()

! element iel stores [iel, 2*iel, 3*iel]
CALL obj%Initiate( &
  name="scalarMeshField", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%space, rank=fevaropt%scalar, s=[nns], mesh=amesh)

BLOCK
  TYPE(FEVariable_) :: fevar
  REAL(DFP), ALLOCATABLE :: val(:)
  INTEGER(I4B) :: iel, ii
  ALLOCATE (val(nns))
  DO iel = 1, telements
    DO ii = 1, nns
      val(ii) = REAL(ii * iel, DFP)
    END DO
    fevar = NodalVariable(val, TypeFEVariableScalar, TypeFEVariableSpace)
    CALL obj%Insert(globalElement=iel, islocal=math%yes, fevar=fevar)
  END DO
END BLOCK

! Test 1: the properties and the capacity come from the mesh field
BLOCK
  TYPE(FEVariable_) :: found
  INTEGER(I4B) :: iel, ii
  LOGICAL(LGT) :: isok

  CALL obj%InitiateFEVariable(fevar=found)
  CALL OK(found%rank .EQ. fevaropt%scalar, "InitiateFEVariable: rank")
  CALL OK(found%varType .EQ. fevaropt%space, "InitiateFEVariable: varType")
  CALL OK(found%defineOn .EQ. fevaropt%nodal, &
          "InitiateFEVariable: defineOn")
  CALL OK(found%capacity .GE. nns, "InitiateFEVariable: capacity")

  ! Test 2: Get_ reads every element
  isok = .TRUE.
  DO iel = 1, telements
    CALL obj%Get_(globalElement=iel, islocal=math%yes, fevar=found)
    isok = isok .AND. (found%len .EQ. nns)
    DO ii = 1, nns
      isok = isok .AND. (ABS(found%val(ii) - REAL(ii * iel, DFP)) .LT. tol)
    END DO
  END DO
  CALL OK(isok, "Get_ values")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
