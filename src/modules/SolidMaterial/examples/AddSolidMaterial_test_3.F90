!> author: Shion Shimizu
! date: 2026-12-18
! summary: Set only the region of a solid material that already exists
!
! AddSolidMaterial may be called a second time without materialName,
! with region and solidMaterialToMesh only. It then sets the region of
! the material and keeps the material itself. No error is raised.
!
! The tests check:
!
! - no error is raised,
! - the material entry is the same object as before,
! - solidMaterialToMesh(materialNo) is the copied region.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE MeshSelection_Class, ONLY: MeshSelection_
USE SolidMaterial_Class, ONLY: AddSolidMaterial
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tMaterials = 2
TYPE(SolidMaterialPointer_) :: obj(tMaterials)
TYPE(MeshSelection_) :: region
TYPE(MeshSelection_) :: toMesh(tMaterials)
CLASS(SolidMaterial_), POINTER :: first
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

CALL AddSolidMaterial(obj=obj, tMaterials=tMaterials, materialNo=1, &
                      materialName="solid")
first => obj(1)%ptr

nerr = e%GetCounter(EXCEPTION_ERROR)
CALL region%Initiate()
CALL AddSolidMaterial(obj=obj, tMaterials=tMaterials, materialNo=1, &
                      region=region, solidMaterialToMesh=toMesh)

! Test 1: no error
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "region only: no error")

! Test 2: the material is kept
CALL OK(ASSOCIATED(obj(1)%ptr, first), "region only: material kept")

! Test 3: the region is copied
CALL OK(toMesh(1)%IsInitiated(), "region only: region copied")

CALL e%SetStopOnError(math%yes)
first => NULL()
CALL obj(1)%ptr%DEALLOCATE()
DEALLOCATE (obj(1)%ptr)
CALL region%DEALLOCATE()
CALL toMesh(1)%DEALLOCATE()

END PROGRAM main
