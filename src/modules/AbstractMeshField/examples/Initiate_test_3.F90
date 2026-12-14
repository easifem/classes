!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Initiate a mesh field from a user function
!
! Initiate(mesh, func, name, engine) takes rank and varType from the
! user function. It allocates the memory only. Insert(func) fills all
! the elements, and Set(func) updates all the elements.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_) :: obj
TYPE(UserFunction_) :: func
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()

CALL func%Initiate(name="func", returnType=fevaropt%scalar, &
                   argType=fevaropt%constant)
CALL func%SetScalarConstantVal(val=2.0_DFP)

CALL obj%Initiate(mesh=amesh, func=func, name="func", &
                  engine=engineopt%native_serial)

! Test 1: options come from the user function
BLOCK
  CALL OK(obj%IsInitiated(), "IsInitiated")
  CALL OK(obj%GetRank() .EQ. fevaropt%scalar, "GetRank")
  CALL OK(obj%GetVarType() .EQ. fevaropt%constant, "GetVarType")
  CALL OK(obj%GetDefineOn() .EQ. fevaropt%nodal, "GetDefineOn")
  CALL OK(obj%GetTotalElements() .EQ. telements, "GetTotalElements")
END BLOCK

! Test 2: Insert(func) fills all the elements
BLOCK
  CALL obj%Insert(func=func)
  CALL OK(Check(2.0_DFP), "Insert(func)")
END BLOCK

! Test 3: Set(func) updates all the elements
BLOCK
  CALL func%SetScalarConstantVal(val=3.0_DFP)
  CALL obj%Set(func=func)
  CALL OK(Check(3.0_DFP), "Set(func)")
END BLOCK

CALL obj%DEALLOCATE()
CALL func%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

! Every element should contain want
FUNCTION Check(want) RESULT(ans)
  REAL(DFP), INTENT(IN) :: want
  LOGICAL(LGT) :: ans
  TYPE(FEVariable_) :: found
  INTEGER(I4B) :: iel

  ans = .TRUE.
  DO iel = 1, telements
    CALL obj%Get(globalElement=iel, islocal=math%yes, fevar=found)
    ans = ans .AND. (ABS(found%val(1) - want) .LT. tol)
  END DO
END FUNCTION Check

END PROGRAM main
