!> author: Shion Shimizu
! date: 2026-12-18
! summary: Add with a fevar of the wrong size is a debug error
!
! The size of fevar must be equal to the size of the element data. A
! scalar space field on triangles has 3 values per element; fevar here
! has 1 value. In a debug build both Add routines raise one error and
! return without changing the data. A release build has no check, and
! the call would read past the end of fevar, so the test calls Add only
! in a debug build.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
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
TYPE(FEVariable_) :: fevar, small
INTEGER(I4B) :: telements, nns, nerr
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

! fevar of size 1
small = NodalVariable(2.0_DFP, TypeFEVariableScalar, TypeFEVariableConstant)
CALL e%SetStopOnError(math%no)

#ifdef DEBUG_VER
! Test 1: Add(globalElement, ...) raises one error, data unchanged
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Add(globalElement=1, islocal=math%yes, scale=1.0_DFP, &
               fevar=small)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. 1, "Add(globalElement): one error")
  CALL OK(Check(1.0_DFP, 1.0_DFP), "Add(globalElement): data unchanged")
END BLOCK

! Test 2: Add(scale, fevar) raises one error, data unchanged
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Add(scale=1.0_DFP, fevar=small)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. 1, "Add(scale, fevar): one error")
  CALL OK(Check(1.0_DFP, 1.0_DFP), "Add(scale, fevar): data unchanged")
END BLOCK
#else
CALL OK(.TRUE., "release build: no check, Add not called")
#endif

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
