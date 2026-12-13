!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Insert and Set a mesh field from the materials of a medium
!
! Each element of the mesh has a material number for a medium.
! Insert(medium, material, name) and Set(medium, material, name) take
! the user function of the property `name` from material(m)%ptr, and
! use it in the elements whose material is m.
!
! Here element 1 has material 2 and all other elements have material 1.
! The density of material 1 is 1, and of material 2 is 2.
!
! AbstractMaterial_ is abstract, so the test uses an empty child type.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE AbstractMaterial_Class, ONLY: AbstractMaterialPointer_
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
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, medium = 1
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_) :: obj
TYPE(TestMaterial_), TARGET :: mat1, mat2
TYPE(AbstractMaterialPointer_) :: material(2)
TYPE(UserFunction_), POINTER :: rho1, rho2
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

CALL AbstractMaterialInitiate(mat1, name="mat1")
CALL mat1%AddMaterial(name="density")
rho1 => mat1%GetMaterialPointer("density")
CALL rho1%Initiate(name="density", returnType=fevaropt%scalar, &
                   argType=fevaropt%constant)
CALL rho1%SetScalarConstantVal(val=1.0_DFP)

CALL AbstractMaterialInitiate(mat2, name="mat2")
CALL mat2%AddMaterial(name="density")
rho2 => mat2%GetMaterialPointer("density")
CALL rho2%Initiate(name="density", returnType=fevaropt%scalar, &
                   argType=fevaropt%constant)
CALL rho2%SetScalarConstantVal(val=2.0_DFP)

material(1)%ptr => mat1
material(2)%ptr => mat2

CALL obj%Initiate( &
  name="density", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%constant, rank=fevaropt%scalar, s=[1], mesh=amesh)

! Test 1: Insert(medium, material, name)
BLOCK
  CALL obj%Insert(medium=medium, material=material, name="density")
  CALL OK(Check(2.0_DFP, 1.0_DFP), "Insert(medium, material, name)")
END BLOCK

! Test 2: Set(medium, material, name)
BLOCK
  CALL rho1%SetScalarConstantVal(val=10.0_DFP)
  CALL rho2%SetScalarConstantVal(val=20.0_DFP)
  CALL obj%Set(medium=medium, material=material, name="density")
  CALL OK(Check(20.0_DFP, 10.0_DFP), "Set(medium, material, name)")
END BLOCK

rho1 => NULL()
rho2 => NULL()
material(1)%ptr => NULL()
material(2)%ptr => NULL()
CALL obj%DEALLOCATE()
CALL mat1%DEALLOCATE()
CALL mat2%DEALLOCATE()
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
