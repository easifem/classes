! Set_test_6: Set with a quadField that is not initiated (#1993)
! - all properties are constant, so no block needs the quadrature points
! - Initiate and Set get the same quadField, which is never initiated
! - vector field: block [a, b] of the material in every element
! - scalar field: block [a] of the material in every element

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE AbstractMaterial_Class, ONLY: AbstractMaterialPointer_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MeshField_Class, ONLY: MeshField_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractMeshField_test.toml"
INTEGER(I4B), PARAMETER :: medium = 1
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(FEDomain_) :: dom
TYPE(MeshField_) :: quadField, obj
TYPE(TestMaterial_), TARGET :: mat1, mat2
TYPE(AbstractMaterialPointer_) :: material(2)
TYPE(String) :: propNames(2)
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B) :: telements
LOGICAL(LGT) :: isok

CALL Setup()

CALL OK(.NOT. quadField%IsInitiated(), "quadField is not initiated")

CALL obj%Initiate(name="props", mesh=mesh, medium=medium, &
                  material=material, propNames=propNames, &
                  defineOn=fevaropt%quadrature, &
                  engine=engineopt%native_serial, quadField=quadField)
CALL obj%Set(medium=medium, material=material, propNames=propNames, &
             quadField=quadField)
isok = CheckValues(nprop=2)
CALL OK(isok, "vector: a, b of both materials")
CALL obj%DEALLOCATE()

CALL obj%Initiate(name="a", mesh=mesh, medium=medium, &
                  material=material, propNames=propNames(1:1), &
                  defineOn=fevaropt%quadrature, &
                  engine=engineopt%native_serial, quadField=quadField, &
                  RANK=fevaropt%scalar)
CALL obj%Set(medium=medium, material=material, propNames=propNames(1:1), &
             quadField=quadField)
isok = CheckValues(nprop=1)
CALL OK(isok, "scalar: a of both materials")
CALL obj%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                CheckValues
!----------------------------------------------------------------------------

!> Block of every element: one column [1, 2] for material 1 and [3, 4]
! for material 2, the first nprop rows of it

FUNCTION CheckValues(nprop) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: nprop
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: iel, nrow, ncol
  REAL(DFP) :: val(2, 4), expected(2)

  ans = telements .GT. 1
  iel_loop: DO iel = 1, telements
    expected = [1.0_DFP, 2.0_DFP]
    IF (MOD(iel, 2) .EQ. 0) expected = [3.0_DFP, 4.0_DFP]
    CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, &
                              ans=val, nrow=nrow, ncol=ncol)
    ans = ans .AND. nrow * ncol .EQ. nprop .AND. &
          ALL(ABS(RESHAPE(val(1:nrow, 1:ncol), [nprop]) &
                  - expected(1:nprop)) .LT. tol)
  END DO iel_loop
END FUNCTION CheckValues

!----------------------------------------------------------------------------
!                                                                      Setup
!----------------------------------------------------------------------------

!> Mesh; material 1 (a = 1, b = 2) in the odd elements, material 2
! (a = 3, b = 4) in the even elements, all constant

SUBROUTINE Setup()
  INTEGER(I4B) :: iel

  CALL e%SetQuietMode(math%yes)
  CALL dom%ImportFromToml(fileName=tomlFileName, tomlName="domain")
  mesh => dom%GetMeshPointer()
  telements = mesh%GetTotalElements()

  CALL mesh%SetMaterial(medium=medium, material=1)
  DO iel = 2, telements, 2
    CALL mesh%SetMaterial(medium=medium, material=2, globalElement=iel, &
                          islocal=math%yes)
  END DO

  CALL AbstractMaterialInitiate(mat1, name="mat1")
  CALL AbstractMaterialInitiate(mat2, name="mat2")
  CALL AddConstant(mat1, "a", 1.0_DFP)
  CALL AddConstant(mat1, "b", 2.0_DFP)
  CALL AddConstant(mat2, "a", 3.0_DFP)
  CALL AddConstant(mat2, "b", 4.0_DFP)
  material(1)%ptr => mat1
  material(2)%ptr => mat2
  propNames(1) = "a"
  propNames(2) = "b"
END SUBROUTINE Setup

!----------------------------------------------------------------------------
!                                                                AddConstant
!----------------------------------------------------------------------------

!> A constant scalar property `name` of `mat`

SUBROUTINE AddConstant(mat, name, val)
  TYPE(TestMaterial_), INTENT(INOUT) :: mat
  CHARACTER(*), INTENT(IN) :: name
  REAL(DFP), INTENT(IN) :: val
  TYPE(UserFunction_), POINTER :: func

  CALL mat%AddMaterial(name=name)
  func => mat%GetMaterialPointer(name)
  CALL func%Initiate(name=name, returnType=fevaropt%scalar, &
                     argType=fevaropt%constant)
  CALL func%SetScalarConstantVal(val=val)
  func => NULL()
END SUBROUTINE AddConstant

END PROGRAM main
