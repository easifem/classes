!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Initiate, Insert and Set a mesh field from a material
!
! A material stores a user function for each property name.
! Initiate(mesh, material, name, engine) takes the user function of
! the property `name` from the material. Insert(material, name) fills
! all the elements, and Set(material, name) updates them.
!
! AbstractMaterial_ is abstract, so the test uses an empty child type.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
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

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_) :: obj
TYPE(TestMaterial_) :: material
TYPE(UserFunction_), POINTER :: func
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()

! material with one property, density = 5
CALL AbstractMaterialInitiate(material, name="steel")
CALL material%AddMaterial(name="density")
func => material%GetMaterialPointer("density")
CALL func%Initiate(name="density", returnType=fevaropt%scalar, &
                   argType=fevaropt%constant)
CALL func%SetScalarConstantVal(val=5.0_DFP)

CALL obj%Initiate(mesh=amesh, material=material, name="density", &
                  engine=engineopt%native_serial)

! Test 1: options come from the user function of the material
BLOCK
  CALL OK(obj%IsInitiated(), "IsInitiated")
  CALL OK(obj%GetRank() .EQ. fevaropt%scalar, "GetRank")
  CALL OK(obj%GetVarType() .EQ. fevaropt%constant, "GetVarType")
  CALL OK(obj%GetTotalElements() .EQ. telements, "GetTotalElements")
END BLOCK

! Test 2: Insert(material, name) fills all the elements
BLOCK
  CALL obj%Insert(material=material, name="density")
  CALL OK(Check(5.0_DFP), "Insert(material, name)")
END BLOCK

! Test 3: Set(material, name) updates all the elements
BLOCK
  CALL func%SetScalarConstantVal(val=7.0_DFP)
  CALL obj%Set(material=material, name="density")
  CALL OK(Check(7.0_DFP), "Set(material, name)")
END BLOCK

func => NULL()
CALL obj%DEALLOCATE()
CALL material%DEALLOCATE()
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
