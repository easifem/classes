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

MODULE MSHFile_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE mshElements_Class, ONLY: mshElements_
USE mshEntity_Class, ONLY: mshEntity_
USE mshFormat_Class, ONLY: mshFormat_
USE mshNodes_Class, ONLY: mshNodes_
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE
PUBLIC :: DEALLOCATE
PUBLIC :: MSHPointer_
PUBLIC :: MSHFile_

!----------------------------------------------------------------------------
!                                                                 MSHFile_
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date:         11 June 2021
! summary:         This class handles the mesh generation by gmsh
!
! Changes:
!   - 2026-12-15: Removed the component `buffer`, which had no use

TYPE, EXTENDS(TxtFile_) :: MSHFile_
  PRIVATE
  INTEGER(I4B) :: nsd = 0
    !! highest dimension that has entities in the mesh, from 0 to 3.
    !! It is 2 for a surface mesh, also when the surface is curved in space.
  TYPE(mshFormat_) :: FORMAT
    !! mesh format
  TYPE(mshPhysicalNames_) :: physicalNames
    !! mesh physical groups
  TYPE(mshNodes_) :: nodes
    !! nodes
  TYPE(mshElements_) :: elements
    !! elements
  TYPE(mshEntity_), ALLOCATABLE :: pointEntities(:)
    !! point entities
  TYPE(mshEntity_), ALLOCATABLE :: curveEntities(:)
    !! curve entities
  TYPE(mshEntity_), ALLOCATABLE :: surfaceEntities(:)
    !! surface entities
  TYPE(mshEntity_), ALLOCATABLE :: volumeEntities(:)
    !! volume entities
CONTAINS
  PRIVATE
  FINAL :: msh_Final
      !! Finalizer
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => msh_Deallocate
      !! deallocate the data
  PROCEDURE, PASS(obj) :: Export_hdf5 => msh_Export_hdf5
      !! Export to an hdf5 file
  PROCEDURE, PASS(obj) :: Export_txtfile => msh_Export_txtfile
      !! Export to a text file
  GENERIC, PUBLIC :: Export => Export_hdf5, Export_txtfile
  PROCEDURE, PUBLIC, PASS(obj) :: MSHFileRead => msh_Read
      !! Read the mesh file
  GENERIC, PUBLIC :: READ => MSHFileRead
  PROCEDURE, PUBLIC, PASS(obj) :: ReadPointEntities => &
    msh_ReadPointEntities
      !! Read the point entities
  PROCEDURE, PUBLIC, PASS(obj) :: ReadCurveEntities => &
    msh_ReadCurveEntities
      !! Read the curve entities
  PROCEDURE, PUBLIC, PASS(obj) :: ReadSurfaceEntities => &
    msh_ReadSurfaceEntities
      !! Read the surface entities
  PROCEDURE, PUBLIC, PASS(obj) :: ReadVolumeEntities => &
    msh_ReadVolumeEntities
      !! Read the volume entities
  PROCEDURE, PUBLIC, PASS(obj) :: ReadNodes => msh_ReadNodes
      !! Read the nodes
  PROCEDURE, PUBLIC, PASS(obj) :: ReadElements => msh_ReadElements
      !! Read the elements

  PROCEDURE, PUBLIC, PASS(obj) :: ExportNodes => msh_ExportNodes
      !! Write the nodes to a text file
  PROCEDURE, PUBLIC, PASS(obj) :: ExportElements => msh_ExportElements
      !! Write the elements to a text file

  PROCEDURE, PUBLIC, PASS(obj) :: GetIntNodeNumber => msh_GetIntNodeNumber
      !! Get the node numbers of an entity
  PROCEDURE, PUBLIC, PASS(obj) :: SetNodeCoord => msh_SetNodeCoord
      !! Set the node coordinates of an entity
END TYPE MSHFile_

!----------------------------------------------------------------------------
!                                                                MSHPointer_
!----------------------------------------------------------------------------

TYPE :: MSHPointer_
  CLASS(MSHFile_), POINTER :: Ptr => NULL()
END TYPE MSHPointer_

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `MSHFile_`
!
! The compiler calls this routine when a `MSHFile_` object goes out of
! scope. It clears the mesh data and closes the file, as `DEALLOCATE`
! does.
!
! See also: [[MSHFile_:DEALLOCATE]]

INTERFACE
  MODULE SUBROUTINE msh_Final(obj)
    TYPE(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object
  END SUBROUTINE msh_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Clears the mesh data and closes the file
!
! This routine frees the mesh format, the physical names, the nodes,
! the elements and all entities. It resets `nsd` to 0. Then it closes
! the file.
!
! If `Delete` is true, the routine deletes the file on disk. Otherwise
! it closes the file.
!
! After this call you can initiate and read the object again.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/Deallocate_test_1.F90)

INTERFACE DEALLOCATE
  MODULE SUBROUTINE msh_Deallocate(obj, Delete)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: Delete
    !! if true, delete the file on disk; default is false
  END SUBROUTINE msh_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                           Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Exports the mesh to an HDF5 file
!
! This routine writes the mesh data under `group` in `hdf5`. It writes
! these items:
!
! 1. the mesh dimension `NSD` and the mesh format;
! 2. the physical names, if the object has them;
! 3. the node and element information;
! 4. the number of point, curve, surface and volume entities, and each
!    entity;
! 5. the node coordinates, `nodeCoord`, and the map `local_nptrs`.
!
! The mesh format has the datasets `version`, `majorVersion`,
! `minorVersion` and `engine`. The value of `engine` is `GMSH` and the
! format line of the mesh file, for example `GMSH 4.1 0 8`.
!
! @note
! `NSD` is the highest dimension that has entities. It is 2 for a surface
! mesh in 3D space. `nodeCoord` always has three rows. [[AbstractDomain_]]
! reads `NSD` and takes its cells from the mesh of that dimension.
! @endnote
!
! The routine raises an error if `hdf5` is not open or has no write
! permission.
!
! Call it as `obj%Export(hdf5=hdf5, group=group)`.
!
! Changes:
!   - 2026-12-15: Writes the format of the mesh file to `engine`
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/Export_test_1.F90)
! - [test 3](|classes|MSHFile/examples/Export_test_3.F90)
!   with the mesh format in `engine`
!
! See also: [[MSHFile_:Export_txtfile]]

INTERFACE
  MODULE SUBROUTINE msh_Export_hdf5(obj, hdf5, group)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object, already read
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! the HDF5 file; it must be open with write permission
    CHARACTER(*), INTENT(IN) :: group
    !! the group in `hdf5` that holds the mesh data
  END SUBROUTINE msh_Export_hdf5
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Exports the mesh to a text file in the Gmsh format
!
! This routine writes the mesh to `afile` in these steps:
!
! 1. the mesh format;
! 2. the physical names;
! 3. the entities, as a `$Entities` section;
! 4. the nodes, as a `$Nodes` section;
! 5. the elements, as a `$Elements` section.
!
! The routine raises an error if `afile` is not open or has no write
! permission.
!
! Call it as `obj%Export(afile=afile)`.
!
! Changes:
!   - 2026-12-15: Prints no progress messages to the standard output
!
! Examples
!
! - [test 2](|classes|MSHFile/examples/Export_test_2.F90)
! - [test 4](|classes|MSHFile/examples/Export_test_4.F90)
!   that checks the standard output
!
! See also: [[MSHFile_:Export_hdf5]], [[MSHFile_:ExportNodes]],
! [[MSHFile_:ExportElements]]

INTERFACE
  MODULE SUBROUTINE msh_Export_txtfile(obj, afile)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object, already read
    CLASS(TxtFile_), INTENT(INOUT) :: afile
    !! the output text file; it must be open with write permission
  END SUBROUTINE msh_Export_txtfile
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ExportNodes@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes the `$Nodes` section of a Gmsh text file
!
! This routine writes the node header first. Then it writes the nodes
! of each point, curve, surface and volume entity. It ends with the
! `$EndNodes` line.
!
! The routine writes one block for each entity, also when the entity has
! no nodes. The header gives the number of these blocks. It can differ
! from the number in the mesh file, because a mesh file can omit empty
! blocks.
!
! @note
! The routine does not check that `afile` is open.
! @endnote
!
! Changes:
!   - 2026-12-15: The header gives the number of blocks written
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/ExportNodes_test_1.F90)
! - [test 2](|classes|MSHFile/examples/ExportNodes_test_2.F90)
!   with a mesh file that omits empty node blocks
!
! See also: [[MSHFile_:Export_txtfile]]

INTERFACE
  MODULE SUBROUTINE msh_ExportNodes(obj, afile)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object, already read
    CLASS(TxtFile_), INTENT(INOUT) :: afile
    !! the output text file; it must be open with write permission
  END SUBROUTINE msh_ExportNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ExportElements@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes the `$Elements` section of a Gmsh text file
!
! This routine writes the element header first. Then it writes the
! elements of each point, curve, surface and volume entity. It ends
! with the `$EndElements` line.
!
! @note
! The routine does not check that `afile` is open.
! @endnote
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/ExportElements_test_1.F90)
!
! See also: [[MSHFile_:Export_txtfile]]

INTERFACE
  MODULE SUBROUTINE msh_ExportElements(obj, afile)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object, already read
    CLASS(TxtFile_), INTENT(INOUT) :: afile
    !! the output text file; it must be open with write permission
  END SUBROUTINE msh_ExportElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Read@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Reads a Gmsh `.msh` file into the object
!
! This routine reads the open file `obj` and fills the mesh data. It
! reads in these steps:
!
! 1. the mesh format;
! 2. the physical names;
! 3. the point, curve, surface and volume entities;
! 4. the nodes;
! 5. the elements.
!
! It sets `nsd` to the highest dimension that has entities. This can be
! smaller than the dimension of the space, for example for a shell. The
! routine also counts the nodes in each physical group.
!
! Gmsh writes only the named groups to the `$PhysicalNames` section. The
! routine ignores a physical group without a name. The entities keep the
! tag of that group. The file can also have no `$PhysicalNames` section.
!
! The file must be open with read permission. Otherwise the routine
! raises an error and returns.
!
! The routine supports major version 4 of the format. A version 2 file
! has no `$Entities` section, so the routine raises an error.
!
! @note
! The routine assigns `error` when it reaches the end. It leaves
! `error` untouched when the file is not open or has no read access.
! @endnote
!
! Call it as `obj%READ()`.
!
! Changes:
!   - 2026-12-15: Reads files that have physical groups without a name
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/Read_test_1.F90)
! - [test 2](|classes|MSHFile/examples/Read_test_2.F90)
!   with named and unnamed physical groups
! - [test 3](|classes|MSHFile/examples/Read_test_3.F90)
!   without a `$PhysicalNames` section

INTERFACE
  MODULE SUBROUTINE msh_Read(obj, error)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object; it must be open
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: error
    !! error code; 0 means success
  END SUBROUTINE msh_Read
END INTERFACE

!----------------------------------------------------------------------------
!                                               ReadPointEntities@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reads the point entities from the `$Entities` section
!
! This routine reads `te` point entities from the open file. A point
! entity has dimension 0.
!
! 1. It frees `obj%PointEntities` if it holds data.
! 2. It allocates `obj%PointEntities` with size `te`. It skips this
!    step when `te` is 0.
! 3. It reads each entity from the file.
! 4. It adds the entity number to each physical group the entity
!    belongs to. It skips a group that has no name in the file.
!
! @note
! `obj%Read` calls this routine. Call `obj%Read` instead.
! @endnote
!
! Changes:
!   - 2026-12-15: Skips physical groups without a name
!
! See also: [[MSHFile_:Read]]

INTERFACE
  MODULE SUBROUTINE msh_ReadPointEntities(obj, te)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object; the file must be open
    INTEGER(I4B), INTENT(IN) :: te
    !! total number of point entities, as given in the file
  END SUBROUTINE msh_ReadPointEntities
END INTERFACE

!----------------------------------------------------------------------------
!                                               ReadCurveEntities@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reads the curve entities from the `$Entities` section
!
! This routine reads `te` curve entities from the open file. A curve
! entity has dimension 1.
!
! 1. It frees `obj%CurveEntities` if it holds data.
! 2. It allocates `obj%CurveEntities` with size `te`. It skips this
!    step when `te` is 0.
! 3. It reads each entity from the file.
! 4. It adds the entity number to each physical group the entity
!    belongs to. It skips a group that has no name in the file.
!
! @note
! `obj%Read` calls this routine. Call `obj%Read` instead.
! @endnote
!
! Changes:
!   - 2026-12-15: Skips physical groups without a name
!
! See also: [[MSHFile_:Read]]

INTERFACE
  MODULE SUBROUTINE msh_ReadCurveEntities(obj, te)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object; the file must be open
    INTEGER(I4B), INTENT(IN) :: te
    !! total number of curve entities, as given in the file
  END SUBROUTINE msh_ReadCurveEntities
END INTERFACE

!----------------------------------------------------------------------------
!                                              ReadSurfaceEntities@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reads the surface entities from the `$Entities` section
!
! This routine reads `te` surface entities from the open file. A
! surface entity has dimension 2.
!
! 1. It frees `obj%SurfaceEntities` if it holds data.
! 2. It allocates `obj%SurfaceEntities` with size `te`. It skips this
!    step when `te` is 0.
! 3. It reads each entity from the file.
! 4. It adds the entity number to each physical group the entity
!    belongs to. It skips a group that has no name in the file.
!
! @note
! `obj%Read` calls this routine. Call `obj%Read` instead.
! @endnote
!
! Changes:
!   - 2026-12-15: Skips physical groups without a name
!
! See also: [[MSHFile_:Read]]

INTERFACE
  MODULE SUBROUTINE msh_ReadSurfaceEntities(obj, te)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object; the file must be open
    INTEGER(I4B), INTENT(IN) :: te
    !! total number of surface entities, as given in the file
  END SUBROUTINE msh_ReadSurfaceEntities
END INTERFACE

!----------------------------------------------------------------------------
!                                              ReadVolumeEntities@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reads the volume entities from the `$Entities` section
!
! This routine reads `te` volume entities from the open file. A volume
! entity has dimension 3.
!
! 1. It frees `obj%VolumeEntities` if it holds data.
! 2. It allocates `obj%VolumeEntities` with size `te`. It skips this
!    step when `te` is 0.
! 3. It reads each entity from the file.
! 4. It adds the entity number to each physical group the entity
!    belongs to. It skips a group that has no name in the file.
!
! @note
! `obj%Read` calls this routine. Call `obj%Read` instead.
! @endnote
!
! Changes:
!   - 2026-12-15: Skips physical groups without a name
!
! See also: [[MSHFile_:Read]]

INTERFACE
  MODULE SUBROUTINE msh_ReadVolumeEntities(obj, te)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object; the file must be open
    INTEGER(I4B), INTENT(IN) :: te
    !! total number of volume entities, as given in the file
  END SUBROUTINE msh_ReadVolumeEntities
END INTERFACE

!----------------------------------------------------------------------------
!                                                        ReadNodes@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reads the `$Nodes` section and stores the nodes in the entities
!
! This routine reads the node header. Then it reads the nodes block by
! block, one block for each entity.
!
! For each block, it reads the node numbers and the coordinates. It
! stores both in the point, curve, surface or volume entity that owns
! the block. Each node has three coordinates.
!
! The routine raises an error if it fails to read the header. It also
! raises an error if it does not find the entity of a block.
!
! @note
! Read the entities first, with the `Read*Entities` routines. The
! routine needs them to store the nodes.
! @endnote
!
! See also: [[MSHFile_:Read]]

INTERFACE
  MODULE SUBROUTINE msh_ReadNodes(obj)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object; the file must be open
  END SUBROUTINE msh_ReadNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ReadElements@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reads the `$Elements` section and stores the elements in the
!   entities
!
! This routine reads the element header. Then it reads the elements
! block by block, one block for each entity.
!
! For each block, it reads the element numbers and the node numbers of
! each element. It stores them, with the element type, in the entity
! that owns the block.
!
! It also adds the number of elements in the block to each physical
! group of that entity. It skips a group that has no name in the file.
!
! The routine raises an error if it fails to read the header. It also
! raises an error if a block has no elements or an unknown element type.
!
! @note
! Read the entities first, with the `Read*Entities` routines. The
! routine needs them to store the elements.
! @endnote
!
! Changes:
!   - 2026-12-15: Skips physical groups without a name
!
! See also: [[MSHFile_:Read]]

INTERFACE
  MODULE SUBROUTINE msh_ReadElements(obj)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object; the file must be open
  END SUBROUTINE msh_ReadElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetIntNodeNumber
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the node numbers of one entity
!
! This function returns the node numbers stored in the entity with
! dimension `dim` and tag `tag`. The dimension 0 selects a point, 1 a
! curve, 2 a surface and 3 a volume.
!
! `tag` is the Gmsh tag of the entity, as in the mesh file. The tags can
! have gaps.
!
! @note
! The mesh must have an entity with this dimension and tag. The routine
! checks this in debug mode and raises an error.
! @endnote
!
! Changes:
!   - 2026-12-15: `tag` is the Gmsh tag, not the position of the entity
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE - node numbers of the entity
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/GetIntNodeNumber_test_1.F90)
! - [test 2](|classes|MSHFile/examples/GetIntNodeNumber_test_2.F90)
!   with gaps in the entity tags
!
! See also: [[MSHFile_:SetNodeCoord]]

INTERFACE
  MODULE FUNCTION msh_GetIntNodeNumber(obj, dim, Tag) RESULT(ans)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object, already read
    INTEGER(I4B), INTENT(IN) :: dim
    !! entity dimension, from 0 to 3
    INTEGER(I4B), INTENT(IN) :: tag
    !! Gmsh tag of the entity, as in the mesh file
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! node numbers of the entity
  END FUNCTION msh_GetIntNodeNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                             SetNodeCoord
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Stores the node coordinates in one entity
!
! This routine stores `NodeCoord` in the entity with dimension `dim`
! and tag `tag`. The dimension 0 selects a point, 1 a curve, 2 a
! surface and 3 a volume.
!
! `tag` is the Gmsh tag of the entity, as in the mesh file. The tags can
! have gaps.
!
! @note
! The mesh must have an entity with this dimension and tag. The routine
! checks this in debug mode and raises an error.
! @endnote
!
! Changes:
!   - 2026-12-15: `tag` is the Gmsh tag, not the position of the entity
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/SetNodeCoord_test_1.F90)
! - [test 2](|classes|MSHFile/examples/SetNodeCoord_test_2.F90)
!   with gaps in the entity tags
!
! See also: [[MSHFile_:GetIntNodeNumber]]

INTERFACE
  MODULE SUBROUTINE msh_SetNodeCoord(obj, dim, tag, NodeCoord)
    CLASS(MSHFile_), INTENT(INOUT) :: obj
    !! the mesh file object, already read
    INTEGER(I4B), INTENT(IN) :: dim
    !! entity dimension, from 0 to 3
    INTEGER(I4B), INTENT(IN) :: tag
    !! Gmsh tag of the entity, as in the mesh file
    REAL(DFP), INTENT(IN) :: NodeCoord(:, :)
    !! node coordinates, one column for each node
  END SUBROUTINE msh_SetNodeCoord
END INTERFACE

END MODULE MSHFile_Class
