!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Insert and Set values in a mesh field by using FEVariable
!
! Set updates the values of a mesh field which is already filled by
! Insert. The size of data in an element must not change.
!
! - Insert(fevar) fills all the elements with the same FEVariable.
! - Set(globalElement, islocal, fevar) updates one element.
! - Set(fevar) updates all the elements.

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
TYPE(FEVariable_) :: fevar
INTEGER(I4B) :: telements, nns
REAL(DFP), ALLOCATABLE :: val(:)

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)

nns = amesh%GetMaxNNE()
telements = amesh%GetTotalElements()

CALL obj%Initiate( &
  name="scalarMeshField", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%space, rank=fevaropt%scalar, s=[nns], mesh=amesh)

ALLOCATE (val(nns))

! Test 1: Insert(fevar) fills all elements with 1
BLOCK
  val = 1.0_DFP
  fevar = NodalVariable(val, TypeFEVariableScalar, TypeFEVariableSpace)
  CALL obj%Insert(fevar=fevar)
  CALL OK(Check(1.0_DFP, 1.0_DFP), "Insert(fevar)")
END BLOCK

! Test 2: Set(globalElement, islocal, fevar) updates element 1 to 5
BLOCK
  val = 5.0_DFP
  fevar = NodalVariable(val, TypeFEVariableScalar, TypeFEVariableSpace)
  CALL obj%Set(globalElement=1, islocal=math%yes, fevar=fevar)
  CALL OK(Check(5.0_DFP, 1.0_DFP), "Set(globalElement, fevar)")
END BLOCK

! Test 3: Set(fevar) updates all elements to 7
BLOCK
  val = 7.0_DFP
  fevar = NodalVariable(val, TypeFEVariableScalar, TypeFEVariableSpace)
  CALL obj%Set(fevar=fevar)
  CALL OK(Check(7.0_DFP, 7.0_DFP), "Set(fevar)")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

! Element 1 should contain first, all other elements should contain rest
FUNCTION Check(first, rest) RESULT(ans)
  REAL(DFP), INTENT(IN) :: first, rest
  LOGICAL(LGT) :: ans
  TYPE(FEVariable_) :: found
  INTEGER(I4B) :: iel
  REAL(DFP) :: want

  ans = .TRUE.
  DO iel = 1, telements
    want = rest
    IF (iel .EQ. 1) want = first
    CALL obj%Get(globalElement=iel, islocal=math%yes, fevar=found)
    ans = ans .AND. (found%len .EQ. nns)
    ans = ans .AND. ALL(ABS(found%val(1:found%len) - want) .LT. tol)
  END DO
END FUNCTION Check

END PROGRAM main
