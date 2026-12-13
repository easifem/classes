!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Add a scaled FEVariable to the elements of a mesh field
!
! Add updates the data of an element: v = v + scale * fevar.
!
! - Add(scale, fevar) adds to all the elements.
! - Add(globalElement, islocal, scale, fevar) adds to one element.
!
! The size of fevar must be equal to the size of element data.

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

! fevar = [1, 1, 1], obj = 1 in all elements
ALLOCATE (val(nns))
val = 1.0_DFP
fevar = NodalVariable(val, TypeFEVariableScalar, TypeFEVariableSpace)
CALL obj%Insert(fevar=fevar)

! Test 1: Add(scale, fevar), obj = 1 + 2 * 1 = 3 in all elements
BLOCK
  CALL obj%Add(scale=2.0_DFP, fevar=fevar)
  CALL OK(Check(3.0_DFP, 3.0_DFP), "Add(scale, fevar)")
END BLOCK

! Test 2: Add(globalElement, ...), obj = 3 + 1 * 1 = 4 in element 1
BLOCK
  CALL obj%Add(globalElement=1, islocal=math%yes, scale=1.0_DFP, &
               fevar=fevar)
  CALL OK(Check(4.0_DFP, 3.0_DFP), "Add(globalElement, scale, fevar)")
END BLOCK

! Test 3: a negative scale subtracts, obj = 4 - 4 * 1 = 0 in element 1
BLOCK
  CALL obj%Add(globalElement=1, islocal=math%yes, scale=-4.0_DFP, &
               fevar=fevar)
  CALL OK(Check(0.0_DFP, 3.0_DFP), "Add with negative scale")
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
