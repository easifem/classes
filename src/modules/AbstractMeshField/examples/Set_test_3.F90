!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Insert and Set a mesh field by user functions of each material
!
! Each element of the mesh has a material number for a medium.
! Insert(medium, func) and Set(medium, func) use func(m)%ptr in the
! elements whose material is m.
!
! Here element 1 has material 2 and all other elements have material 1.
! func(1) is the constant 1 and func(2) is the constant 2.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
USE UserFunction_Class, ONLY: UserFunctionPointer_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, medium = 1
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_) :: obj
TYPE(UserFunction_), TARGET :: f1, f2
TYPE(UserFunctionPointer_) :: func(2)
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()

! material 1 in all elements, material 2 in element 1
CALL amesh%SetTotalMedium(n=1)
CALL amesh%SetMaterial(medium=medium, material=1)
CALL amesh%SetMaterial(medium=medium, material=2, globalElement=1, &
                       islocal=math%yes)

CALL f1%Initiate(name="f1", returnType=fevaropt%scalar, &
                 argType=fevaropt%constant)
CALL f1%SetScalarConstantVal(val=1.0_DFP)
CALL f2%Initiate(name="f2", returnType=fevaropt%scalar, &
                 argType=fevaropt%constant)
CALL f2%SetScalarConstantVal(val=2.0_DFP)
func(1)%ptr => f1
func(2)%ptr => f2

CALL obj%Initiate( &
  name="scalarMeshField", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%constant, rank=fevaropt%scalar, s=[1], mesh=amesh)

! Test 1: Insert(medium, func) uses the function of each material
BLOCK
  CALL obj%Insert(medium=medium, func=func)
  CALL OK(Check(2.0_DFP, 1.0_DFP), "Insert(medium, func)")
END BLOCK

! Test 2: Set(medium, func) updates each element by its function
BLOCK
  CALL f1%SetScalarConstantVal(val=10.0_DFP)
  CALL f2%SetScalarConstantVal(val=20.0_DFP)
  CALL obj%Set(medium=medium, func=func)
  CALL OK(Check(20.0_DFP, 10.0_DFP), "Set(medium, func)")
END BLOCK

func(1)%ptr => NULL()
func(2)%ptr => NULL()
CALL obj%DEALLOCATE()
CALL f1%DEALLOCATE()
CALL f2%DEALLOCATE()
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
    ans = ans .AND. (ABS(found%val(1) - want) .LT. tol)
  END DO
END FUNCTION Check

END PROGRAM main
