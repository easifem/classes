!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Copy the values of a mesh field with the same blocks
!
! CopyValue copies the values of obj2 into obj. Both fields must have
! the same number of elements and the same data shape in each element.
! The name of obj does not change. A typical use is to keep the values
! of an old time step: commit copies current into old.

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
TYPE(MeshField_) :: current, old
INTEGER(I4B) :: telements, nns

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)

nns = amesh%GetMaxNNE()
telements = amesh%GetTotalElements()

CALL current%Initiate( &
  name="current", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%space, rank=fevaropt%scalar, s=[nns], mesh=amesh)
CALL old%Initiate( &
  name="old", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%space, rank=fevaropt%scalar, s=[nns], mesh=amesh)

! current = element number, old = 0
BLOCK
  TYPE(FEVariable_) :: fevar
  REAL(DFP), ALLOCATABLE :: val(:)
  INTEGER(I4B) :: iel
  ALLOCATE (val(nns))
  DO iel = 1, telements
    val = REAL(iel, DFP)
    fevar = NodalVariable(val, TypeFEVariableScalar, TypeFEVariableSpace)
    CALL current%Insert(globalElement=iel, islocal=math%yes, fevar=fevar)
    val = 0.0_DFP
    fevar = NodalVariable(val, TypeFEVariableScalar, TypeFEVariableSpace)
    CALL old%Insert(globalElement=iel, islocal=math%yes, fevar=fevar)
  END DO
END BLOCK

! Test 1: commit, old gets the values of current
BLOCK
  CALL old%CopyValue(obj2=current)
  CALL OK(Check(old, 1.0_DFP), "CopyValue: commit")
END BLOCK

! Test 2: revert, current gets the values of old
BLOCK
  TYPE(FEVariable_) :: fevar
  REAL(DFP), ALLOCATABLE :: val(:)
  ALLOCATE (val(nns))
  val = -1.0_DFP
  fevar = NodalVariable(val, TypeFEVariableScalar, TypeFEVariableSpace)
  CALL current%Set(fevar=fevar)
  CALL current%CopyValue(obj2=old)
  CALL OK(Check(current, 1.0_DFP), "CopyValue: revert")
END BLOCK

CALL current%DEALLOCATE()
CALL old%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

! Every element iel of afield should contain scale * iel
FUNCTION Check(afield, scale) RESULT(ans)
  TYPE(MeshField_), INTENT(IN) :: afield
  REAL(DFP), INTENT(IN) :: scale
  LOGICAL(LGT) :: ans
  TYPE(FEVariable_) :: found
  INTEGER(I4B) :: iel

  ans = .TRUE.
  DO iel = 1, telements
    CALL afield%Get(globalElement=iel, islocal=math%yes, fevar=found)
    ans = ans .AND. (found%len .EQ. nns)
    ans = ans .AND. ALL(ABS(found%val(1:found%len) - &
                            scale * REAL(iel, DFP)) .LT. tol)
  END DO
END FUNCTION Check

END PROGRAM main
