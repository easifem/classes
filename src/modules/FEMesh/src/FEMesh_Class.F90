! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-17
! summary: Finite element mesh class
!
! This module defines the finite element mesh `FEMesh_`.
! It also defines `FEMeshPointer_`, a wrapper that holds a pointer to a
! `FEMesh_`, so that you can build arrays of mesh pointers.
!
! The module has these public items:
!
! - `FEMesh_`, the mesh type. It extends `AbstractMesh_`.
! - `FEMeshPointer_`, the pointer wrapper type.
! - `FEMesh_Pointer`, a function that returns a pointer to a new mesh.
! - `DEALLOCATE`, a generic name that frees an array of `FEMeshPointer_`.
!   The specific procedure is `FEMeshPointerDeallocate`.

MODULE FEMesh_Class
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B, LGT

IMPLICIT NONE

PRIVATE

PUBLIC :: FEMesh_
PUBLIC :: FEMeshPointer_
PUBLIC :: FEMesh_Pointer
PUBLIC :: DEALLOCATE
PUBLIC :: FEMeshPointerDeallocate

!----------------------------------------------------------------------------
!                                                              FEMesh_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-17
! summary: Finite element mesh
!
! `FEMesh_` is the finite element mesh.
! It extends `AbstractMesh_` and adds no components.
! All its methods come from `AbstractMesh_`.
!
! The finalizer `obj_Final` frees the mesh data when the object goes out
! of scope. It also works for arrays of `FEMesh_`.
!
! See also: [[AbstractMesh_]], [[obj_Constructor_1]]

TYPE, EXTENDS(AbstractMesh_) :: FEMesh_
CONTAINS
  FINAL :: obj_Final
  !! Finalizer, frees all mesh data
END TYPE FEMesh_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-17
! summary: Pointer to a FEMesh_
!
! `FEMeshPointer_` wraps one pointer to a `FEMesh_`.
! Fortran has no arrays of pointers, so use an array of this type instead.
!
! The pointer is null by default.
!
! See also: [[FEMesh_Pointer]], [[FEMeshPointerDeallocate]]

TYPE :: FEMeshPointer_
  TYPE(FEMesh_), POINTER :: ptr => NULL()
  !! pointer to the mesh, null by default
END TYPE FEMeshPointer_

!----------------------------------------------------------------------------
!                                     FEMesh_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-17
! summary: Get a pointer to a new FEMesh_
!
! Allocates a new empty `FEMesh_` and returns a pointer to it.
! The mesh holds no data yet.
! Call `Initiate` on the returned pointer to fill it.
!
! The caller owns the mesh.
! Free it with [[FEMeshPointerDeallocate]], or with `DEALLOCATE`
! on the pointer.
!
! Returns:
!   ans : `CLASS(FEMesh_), POINTER` - pointer to the new mesh
!
! Examples
!
! - [test 1](|classes|FEMesh/examples/FEMesh_Pointer_test_1.F90)
!
! See also: [[FEMeshPointerDeallocate]]

INTERFACE FEMesh_Pointer
  MODULE FUNCTION obj_Constructor_1() RESULT(ans)
    CLASS(FEMesh_), POINTER :: ans
    !! pointer to the new mesh
  END FUNCTION obj_Constructor_1
END INTERFACE FEMesh_Pointer

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-17
! summary: Finalizer of FEMesh_
!
! The compiler calls this finalizer when the program frees a `FEMesh_`
! object or the object goes out of scope.
! It removes all data of the mesh by calling `Deallocate`.
!
! The finalizer is elemental, so the compiler calls it for each mesh of an
! array of any rank.
!
! Changes:
!   - 2026-12-20: The finalizer is elemental. Before, the compiler did not
!     call it for arrays, and their mesh data leaked.
!
! Examples
!
! - [test 1](|classes|FEMesh/examples/Final_test_1.F90)
!
! See also: [[AbstractMesh_:Deallocate]]

INTERFACE
  IMPURE ELEMENTAL MODULE SUBROUTINE obj_Final(obj)
    TYPE(FEMesh_), INTENT(INOUT) :: obj
    !! mesh object
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-17
! summary: Deallocate an array of FEMesh_ pointers
!
! Frees every mesh in the array `obj`, then deallocates the array.
! The generic name `DEALLOCATE` calls this routine.
!
! 1. For each associated entry, free the mesh object. The finalizer
!    `obj_Final` removes the data of the mesh.
! 2. Deallocate `obj`.
!
! The routine skips entries that are not associated.
! If `obj` is not allocated, nothing happens.
!
! @warning
! `obj` must own its meshes.
! Each associated `obj(ii)%ptr` must come from `ALLOCATE`, for example
! from `FEMesh_Pointer`.
! It must not point to a `TARGET` variable.
! No two entries may point to the same mesh.
! Other pointers to these meshes dangle after the call.
! @endwarning
!
! Changes:
!   - 2026-10-23: The routine frees the mesh objects (they leaked before)
!   - 2026-12-20: The routine removes the data of each mesh once. Before,
!     it did so twice.
!
! Examples
!
! - [test 1](|classes|FEMesh/examples/FEMeshPointerDeallocate_test_1.F90)
!
! See also: [[FEMesh_Pointer]]

INTERFACE DEALLOCATE
  MODULE SUBROUTINE FEMeshPointerDeallocate(obj)
    TYPE(FEMeshPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! array of mesh pointers, deallocated on return
  END SUBROUTINE FEMeshPointerDeallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE FEMesh_Class
