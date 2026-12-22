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
!

MODULE GmshModelMesh_Class
USE GlobalData, ONLY: DFP, I4B, LGT
IMPLICIT NONE

PRIVATE
PUBLIC :: GmshModelMesh_
PUBLIC :: TypeGmshModelMesh
PUBLIC :: GmshModelMeshPointer_

!----------------------------------------------------------------------------
!                                                             GmshModelMesh_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Gmsh model mesh
!
!# GmshModelMesh_
!
! Gmsh model mesh.
!
TYPE :: GmshModelMesh_
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  PROCEDURE, PUBLIC, PASS(Obj) :: Generate => obj_Generate
  PROCEDURE, PUBLIC, PASS(Obj) :: Partition => obj_Partition
  PROCEDURE, PUBLIC, PASS(Obj) :: Unpartition => obj_Unpartition
  PROCEDURE, PUBLIC, PASS(Obj) :: Optimize => obj_Optimize
  PROCEDURE, PUBLIC, PASS(obj) :: Recombine => obj_Recombine
  PROCEDURE, PUBLIC, PASS(obj) :: Refine => obj_Refine
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
END TYPE GmshModelMesh_

!----------------------------------------------------------------------------
!                                                          TypeGmshModelMesh
!----------------------------------------------------------------------------

TYPE(GmshModelMesh_), PARAMETER :: TypeGmshModelMesh = GmshModelMesh_()

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE :: GmshModelMeshPointer_
  CLASS(GmshModelMesh_), POINTER :: ptr => NULL()
END TYPE GmshModelMeshPointer_

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Initiate gmsh model mesh
!
!# Initiate
!
! Initiate gmsh model mesh.
!
INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj)
    CLASS(GmshModelMesh_), INTENT(INOUT) :: obj
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   Generate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Generate mesh
!
!# Generate
!
! Generate mesh.

INTERFACE
  MODULE FUNCTION obj_Generate(obj, dim) RESULT(ans)
    CLASS(GmshModelMesh_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: dim
    INTEGER(I4B) :: ans
  END FUNCTION obj_Generate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Partition
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Partition the mesh of the current model
!
! Partitions the mesh of the current model into `numPart` partitions.
! Gmsh chooses the partition of each element.
!
! Changes:
!   - 2026-12-22: the C binding follows the gmsh 5.0 API and passes no
!     element tags and no partitions. Before, gmsh read wrong arguments
!     and crashed (#1933).
!
! Returns: 0 on success, else the error code of Gmsh.
!
! Examples
!
! - [test 1](|classes|GmshAPI/examples/Partition_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_Partition(obj, numPart) RESULT(ans)
    CLASS(GmshModelMesh_), INTENT(INOUT) :: obj
    !! mesh of the model
    INTEGER(I4B), INTENT(IN) :: numPart
    !! number of partitions
    INTEGER(I4B) :: ans
  END FUNCTION obj_Partition
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Unpartition
!
!# Unpartition
!
! Unpartition.
!
INTERFACE
  MODULE FUNCTION obj_Unpartition(obj) RESULT(ans)
    CLASS(GmshModelMesh_), INTENT(INOUT) :: obj
    INTEGER(I4B) :: ans
  END FUNCTION obj_Unpartition
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   Optimize
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Optimize the mesh of the current model
!
! Optimizes the mesh with the Gmsh method `method`: empty for the default
! tetrahedral optimizer, "Netgen", "HighOrder", "HighOrderElastic",
! "HighOrderFastCurving", "Laplace2D", "Relocate2D", "Relocate3D",
! "OptimizeQuads", "UntangleMeshGeometry" or "HXT". The routine passes
! the Gmsh default quality 0, which only the HXT optimizer uses.
!
! Changes:
!   - 2026-12-22: the C binding follows the gmsh 5.0 API and passes
!     `quality = 0`. Before, gmsh read a wrong `quality` (#1933).
!
! Returns: 0 on success, else the error code of Gmsh.
!
! Examples
!
! - [test 1](|classes|GmshAPI/examples/Optimize_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_Optimize(obj, method, force, niter, dimTags) &
    RESULT(ans)
    CLASS(GmshModelMesh_), INTENT(INOUT) :: obj
    !! mesh of the model
    CHARACTER(*), INTENT(IN) :: method
    !! name of the optimizer; empty for the default
    INTEGER(I4B), INTENT(IN) :: force, niter
    !! 1 to optimize discrete entities too, and number of iterations
    INTEGER(I4B), INTENT(IN) :: dimTags(:)
    !! entities to optimize as pairs dim1, tag1, dim2, tag2, ...; empty
    !! for all entities
    INTEGER(I4B) :: ans
  END FUNCTION obj_Optimize
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Recombine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Recombine the mesh
!
!# Recombine
!
! Recombining the mesh.
!
INTERFACE
  MODULE FUNCTION obj_Recombine(obj) RESULT(ans)
    CLASS(GmshModelMesh_), INTENT(INOUT) :: obj
    INTEGER(I4B) :: ans
  END FUNCTION obj_Recombine
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Refine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-03-18
! summary: Refine the mesh
!
!# Refine
!
! Refine the mesh.

INTERFACE
  MODULE FUNCTION obj_Refine(obj) RESULT(ans)
    CLASS(GmshModelMesh_), INTENT(INOUT) :: obj
    INTEGER(I4B) :: ans
  END FUNCTION obj_Refine
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   SetOrder
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Set order the mesh
!
!# SetOrder
!
! Set the order the mesh.

INTERFACE
  MODULE FUNCTION obj_SetOrder(obj, order) RESULT(ans)
    CLASS(GmshModelMesh_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: order
    INTEGER(I4B) :: ans
  END FUNCTION obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE GmshModelMesh_Class
