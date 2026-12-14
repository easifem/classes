!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add porous materials to a vector of pointers
!
! AddPorousMaterial (obj_AddPorousMaterial) works on a vector of
! PorousMaterialPointer_. With materialName, it sets obj(materialNo)%ptr
! to a new material from PorousMaterialFactory. The material is not
! initiated. With region and PorousMaterialToMesh, it copies region
! into PorousMaterialToMesh(materialNo).
!
! The tests check that:
!
! - materialName allocates a PorousMaterial_ at materialNo only,
! - without materialName, the pointer stays null,
! - region is copied into PorousMaterialToMesh(materialNo).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MeshSelection_Class, ONLY: MeshSelection_
USE PorousMaterial_Class, ONLY: AddPorousMaterial
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE PorousMaterial_Class, ONLY: PorousMaterialDeallocate
USE PorousMaterial_Class, ONLY: PorousMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(PorousMaterialPointer_), ALLOCATABLE :: obj(:)

CALL e%SetQuietMode(math%yes)
ALLOCATE (obj(3))

! Test 1: materialName allocates the material
BLOCK
  LOGICAL :: isok
  CALL AddPorousMaterial(obj=obj, tMaterials=3, materialNo=2, &
                         materialName="PorousMaterial")
  CALL OK(ASSOCIATED(obj(2)%ptr), "AddPorousMaterial: obj(2) associated")
  CALL OK(.NOT. ASSOCIATED(obj(1)%ptr) .AND. &
          .NOT. ASSOCIATED(obj(3)%ptr), &
          "AddPorousMaterial: other entries null")
  isok = .FALSE.
  SELECT TYPE (p => obj(2)%ptr)
  TYPE IS (PorousMaterial_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "AddPorousMaterial: type is PorousMaterial_")
END BLOCK

! Test 2: no materialName, no allocation
BLOCK
  CALL AddPorousMaterial(obj=obj, tMaterials=3, materialNo=3)
  CALL OK(.NOT. ASSOCIATED(obj(3)%ptr), &
          "AddPorousMaterial: no materialName, pointer null")
END BLOCK

! Test 3: region is copied
BLOCK
  TYPE(MeshSelection_) :: region
  TYPE(MeshSelection_) :: toMesh(3)
  CALL region%Initiate(isSelectionByMeshID=math%yes)
  CALL AddPorousMaterial(obj=obj, tMaterials=3, materialNo=1, &
                         materialName="porousMaterial", &
                         PorousMaterialToMesh=toMesh, region=region)
  CALL OK(ASSOCIATED(obj(1)%ptr), &
          "AddPorousMaterial: name is not case sensitive")
  CALL OK(toMesh(1)%IsInitiated(), "AddPorousMaterial: region copied")
  CALL OK(toMesh(1)%IsSelectionByMeshID(), &
          "AddPorousMaterial: region selection by mesh ID")
  CALL OK(.NOT. toMesh(2)%IsInitiated(), &
          "AddPorousMaterial: other regions untouched")
  CALL region%DEALLOCATE()
END BLOCK

CALL PorousMaterialDeallocate(obj)
END PROGRAM main
