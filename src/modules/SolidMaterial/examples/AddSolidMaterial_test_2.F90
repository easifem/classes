!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add a solid material together with its region
!
! If region and solidMaterialToMesh are both given, AddSolidMaterial
! copies region to solidMaterialToMesh(materialNo). The other entries
! of solidMaterialToMesh do not change.
!
! The tests check:
!
! - the material entry is created,
! - solidMaterialToMesh(materialNo) is the copied region,
! - the other regions stay not initiated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MeshSelection_Class, ONLY: MeshSelection_
USE SolidMaterial_Class, ONLY: AddSolidMaterial
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tMaterials = 3
TYPE(SolidMaterialPointer_) :: obj(tMaterials)
TYPE(MeshSelection_) :: region
TYPE(MeshSelection_) :: toMesh(tMaterials)

CALL e%SetQuietMode(math%yes)

CALL region%Initiate()
CALL AddSolidMaterial(obj=obj, tMaterials=tMaterials, materialNo=2, &
                      materialName="solid", region=region, &
                      solidMaterialToMesh=toMesh)

! Test 1: the material entry is created
BLOCK
  CALL OK(ASSOCIATED(obj(2)%ptr), "AddSolidMaterial: entry 2 associated")
END BLOCK

! Test 2: the region is copied
BLOCK
  CALL OK(toMesh(2)%IsInitiated(), "AddSolidMaterial: region copied")
  CALL OK(.NOT. toMesh(1)%IsInitiated(), &
          "AddSolidMaterial: region 1 unchanged")
  CALL OK(.NOT. toMesh(3)%IsInitiated(), &
          "AddSolidMaterial: region 3 unchanged")
END BLOCK

CALL obj(2)%ptr%DEALLOCATE()
DEALLOCATE (obj(2)%ptr)
CALL region%DEALLOCATE()
CALL toMesh(2)%DEALLOCATE()

END PROGRAM main
