!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add fluid materials to a vector of FluidMaterialPointer_
!
! AddFluidMaterial calls FluidMaterialFactory with materialName and
! points obj(materialNo)%ptr to the new material. The material is not
! initiated; call Initiate on it afterwards.
!
! The tests check:
!
! - materialName "FluidMaterial" creates a FluidMaterial_,
! - other entries stay null,
! - without materialName the entry stays null,
! - the new material can be initiated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FluidMaterial_Class, ONLY: AddFluidMaterial
USE FluidMaterial_Class, ONLY: FluidMaterialDeallocate
USE FluidMaterial_Class, ONLY: FluidMaterialPointer_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FluidMaterialPointer_), ALLOCATABLE :: obj(:)
INTEGER(I4B), PARAMETER :: tMaterials = 3

CALL e%SetQuietMode(math%yes)
ALLOCATE (obj(tMaterials))

! Test 1: materialName creates a material
BLOCK
  CALL AddFluidMaterial(obj=obj, tMaterials=tMaterials, materialNo=1, &
                        materialName="FluidMaterial")
  CALL OK(ASSOCIATED(obj(1)%ptr), "AddFluidMaterial: obj(1) created")
  CALL OK(.NOT. ASSOCIATED(obj(2)%ptr), "AddFluidMaterial: obj(2) null")
  CALL OK(.NOT. ASSOCIATED(obj(3)%ptr), "AddFluidMaterial: obj(3) null")
END BLOCK

! Test 2: without materialName nothing is created
BLOCK
  CALL AddFluidMaterial(obj=obj, tMaterials=tMaterials, materialNo=2)
  CALL OK(.NOT. ASSOCIATED(obj(2)%ptr), &
          "AddFluidMaterial: no materialName, obj(2) null")
END BLOCK

! Test 3: the factory ignores case; the material can be initiated
BLOCK
  CALL AddFluidMaterial(obj=obj, tMaterials=tMaterials, materialNo=3, &
                        materialName="fluidMaterial")
  CALL OK(ASSOCIATED(obj(3)%ptr), "AddFluidMaterial: lower-case name")
  CALL obj(3)%ptr%Initiate(name="oil", &
                           stressStrainModel="NewtonianFluidModel")
  CALL OK(ASSOCIATED(obj(3)%ptr%GetStressStrainModelPointer()), &
          "AddFluidMaterial: material initiated")
END BLOCK

CALL FluidMaterialDeallocate(obj)
END PROGRAM main
