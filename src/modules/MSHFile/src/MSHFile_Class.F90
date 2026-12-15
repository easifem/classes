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
USE BaseType
USE String_Class, ONLY: String
USE GlobalData
USE TxtFile_Class
USE ExceptionHandler_Class, ONLY: e
USE mshFormat_Class
USE mshPhysicalNames_Class
USE mshEntity_Class, ONLY: mshEntity_, TypeMshEntity
USE mshNodes_Class
USE mshElements_Class
USE HDF5File_Class
IMPLICIT NONE
PRIVATE
CHARACTER(*), PARAMETER :: modName = "MSHFile_CLASS"
PUBLIC :: DEALLOCATE
PUBLIC :: MSHPointer_
PUBLIC :: MSHFile_

!----------------------------------------------------------------------------
!                                                                 MSHFile_
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date:         11 June 2021
! summary:         This class handles the mesh generation by gmsh

TYPE, EXTENDS(TxtFile_) :: MSHFile_
  PRIVATE
  TYPE(String), POINTER :: buffer => NULL()
    !! buffer to recoord coommands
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
  PROCEDURE, PASS(obj) :: Export_txtfile => msh_Export_txtfile
      !! Export to the external hdf5 file
  GENERIC, PUBLIC :: Export => Export_hdf5, Export_txtfile
  PROCEDURE, PUBLIC, PASS(obj) :: MSHFileRead => msh_Read
  GENERIC, PUBLIC :: READ => MSHFileRead
      !! initiate the object
  PROCEDURE, PUBLIC, PASS(obj) :: ReadPointEntities => &
    msh_ReadPointEntities
  PROCEDURE, PUBLIC, PASS(obj) :: ReadCurveEntities => &
    msh_ReadCurveEntities
  PROCEDURE, PUBLIC, PASS(obj) :: ReadSurfaceEntities => &
    msh_ReadSurfaceEntities
  PROCEDURE, PUBLIC, PASS(obj) :: ReadVolumeEntities => &
    msh_ReadVolumeEntities
  PROCEDURE, PUBLIC, PASS(obj) :: ReadNodes => msh_ReadNodes
  PROCEDURE, PUBLIC, PASS(obj) :: ReadElements => msh_ReadElements

  PROCEDURE, PUBLIC, PASS(obj) :: ExportNodes => msh_ExportNodes
  PROCEDURE, PUBLIC, PASS(obj) :: ExportElements => msh_ExportElements

  PROCEDURE, PUBLIC, PASS(obj) :: GetIntNodeNumber => msh_GetIntNodeNumber
  PROCEDURE, PUBLIC, PASS(obj) :: SetNodeCoord => msh_SetNodeCoord
END TYPE MSHFile_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! TYPE( MSHFile_ ), PUBLIC, PARAMETER :: TypeMSH = MSHFile_( )

!----------------------------------------------------------------------------
!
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
! the elements and all entities. It resets `nsd` to 0 and frees the
! buffer. Then it closes the file.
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
! Examples
!
! - [test 2](|classes|MSHFile/examples/Export_test_2.F90)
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

!----------------------------------------------------------------------------
! !                                                  Generate@BufferMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This will add mesh generation command to .geo file

! !> authors: Dr. Vikas Sharma
! !
! ! This will add mesh generation command to .geo file

! MODULE FUNCTION mesh_generate( obj, dim ) RESULT( ans )
!   CLASS( MSHFile_ ), INTENT( INOUT ) :: obj
!   INTEGER( I4B ), INTENT( IN ) :: dim
!   INTEGER( I4B ) :: ans
! END FUNCTION mesh_generate
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                        Write@BufferMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This function will dump the buffer content in to a file

! !> authors: Dr. Vikas Sharma
! !
! ! This function will dump the buffer content in to a file

! MODULE FUNCTION mesh_write( obj, UnitNo ) RESULT( ans )
!   CLASS( MSHFile_ ), INTENT( INOUT ) :: obj
!   INTEGER( I4B ), INTENT( IN ) :: UnitNo
!   INTEGER( I4B ) :: ans
! END FUNCTION mesh_write
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                               gmshMesh@ConstructorMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This function will create the [[MSHFile_]] object

! !> authors: Dr. Vikas Sharma
! !
! ! This function will create the [[MSHFile_]] object

! MODULE FUNCTION msh_constuctor1(Path,FileName,Extension,NSD) RESULT(ans)
!   TYPE( MSHFile_ ) :: ans
!   CHARACTER( LEN = * ), INTENT( IN ) :: FileName, Extension, Path
!   INTEGER( I4B ), INTENT( IN ) :: NSD
! END FUNCTION msh_constuctor1
! END INTERFACE

! INTERFACE gmshMesh
!   MODULE PROCEDURE msh_constuctor1
! END INTERFACE gmshMesh

! PUBLIC :: gmshMesh

! !----------------------------------------------------------------------------
! !                                                 Display@ConstructorMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This subroutine display the content of gmshmesh object

! !> authors: Dr. Vikas Sharma
! !
! ! This subroutine display the content of obj

! MODULE SUBROUTINE msh_display( obj, Msg, UnitNo )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   CHARACTER( LEN = * ), INTENT( IN ) :: msg
!   INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: UnitNo
! END SUBROUTINE msh_display
! END INTERFACE

! INTERFACE Display
!   MODULE PROCEDURE msh_display
! END INTERFACE Display

! PUBLIC :: Display
!
! !----------------------------------------------------------------------------
!                                                   TotalNodes@NodesMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This function will return the total number of nodes in mesh

! !> authors: Dr. Vikas Sharma
! !
! ! This function will return the total number of nodes in mesh

! MODULE PURE FUNCTION msh_totalnodes( obj ) RESULT( ans )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   INTEGER( I4B ) :: ans
! END FUNCTION msh_totalnodes
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                      getNodes@NodesMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This subroutine retunr the nodal coordinates

! !> authors: Dr. Vikas Sharma
! !
! !  This subroutine returns the nodal coordinates
! MODULE PURE SUBROUTINE msh_getnodes_array( obj, Nodes )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   REAL( DFP ), ALLOCATABLE, INTENT( INOUT ) :: Nodes( :, : )
! END SUBROUTINE msh_getnodes_array
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                      getNodes@NodesMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This subroutine retunr the nodal coordinates

! !> authors: Dr. Vikas Sharma
! !
! !  This subroutine returns the nodal coordinates
! MODULE SUBROUTINE msh_getnodes_file( obj, UnitNo, Str, EndStr )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   INTEGER( I4B ), INTENT( IN ), OPTIONAL :: UnitNo
!   CHARACTER( LEN = * ), OPTIONAL, INTENT( IN ) :: Str, EndStr
! END SUBROUTINE msh_getnodes_file
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                              TotalElements@ElementsMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This function returns the total element in the mesh

! !> authors: Dr. Vikas Sharma
! !
! ! This function returns the total element in the mesh

! MODULE PURE FUNCTION msh_telements_1( obj ) RESULT( ans )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   INTEGER( I4B ) :: ans
! END FUNCTION msh_telements_1
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                TotalElements@ElementMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This function returns the total element in the mesh

! !> authors: Dr. Vikas Sharma
! !
! ! This function returns the total element in the mesh
! ! Xidim is a codimension based filter
! ! Xidim=0 => Point
! ! Xidim=1 => Curve
! ! Xidim=2 => Surface
! ! Xidim=3 => Volume

! MODULE PURE FUNCTION msh_telements_2( obj, XiDim ) RESULT( ans )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   INTEGER( I4B ), INTENT( IN ) :: XiDim
!   INTEGER( I4B ) :: ans
! END FUNCTION msh_telements_2
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                TotalElements@ElementMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This function returns the total element in the mesh

! !> authors: Dr. Vikas Sharma
! !
! ! This function returns the total element in the mesh
! ! We can filter elements based on `Xidim` and `tag`

! MODULE PURE FUNCTION msh_telements_3( obj, XiDim, Tag ) RESULT( ans )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   INTEGER( I4B ), INTENT( IN ) :: XiDim
!   INTEGER( I4B ), INTENT( IN ) :: Tag( : )
!   INTEGER( I4B ) :: ans
! END FUNCTION msh_telements_3
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                getElements@ElementsMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This subroutine returns a mesh of elements;

! !> authors: Dr. Vikas Sharma
! !
! ! This subroutine returns a single [[mesh_]] object containing all elements

! MODULE SUBROUTINE msh_getelements_1( obj, Meshobj, FEobj )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   CLASS( Mesh_ ), INTENT( INOUT ), TARGET :: Meshobj
!   CLASS( Element_ ), INTENT( IN ) :: FEobj
! END SUBROUTINE msh_getelements_1
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                getElements@ElementsMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This subroutine builds a mesh of elements with same co-dimensions

! !> This subroutine builds a mesh of elements with same co-dimensions
! !
! ! - For `Xidim=nsd` it returns all cell elements
! ! - For `Xidim=nsd-1` it returns all facet elements
! ! - For `Xidim=nsd-2` it returns all line elements
! ! - For `Xidim=nsd-3` it returns all the point elements
! !
! ! @note
! ! If `offset` is present then `Meshobj` should be allocated, in that case
! ! first element will be placed at `Meshobj % elem( offset + 1 )`. Therefore,
! ! there should be sufficient space in `Meshobj` to accomodate all new
! ! coming elements
! ! @endnote

! MODULE SUBROUTINE msh_getelements_2( obj,Meshobj, XiDim, FEobj, Offset )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   CLASS( Mesh_ ), INTENT( INOUT ), TARGET :: Meshobj
!   INTEGER( I4B ), INTENT( IN ) :: XiDim
!   CLASS( Element_ ), INTENT( IN ) :: FEobj
!   INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: Offset
! END SUBROUTINE msh_getelements_2
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                getElements@ElementsMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This subroutine build a [[mesh_]] in [[domain_]] by using [[MSHFile_]]

! !> This subroutine builds a mesh of elements with same co-dimensions
! !
! ! - For `Xidim=nsd` it returns all cell elements
! ! - For `Xidim=nsd-1` it returns all facet elements
! ! - For `Xidim=nsd-2` it returns all line elements
! ! - For `Xidim=nsd-3` it returns all the point elements
! !
! ! If `offset` is present then `Meshobj` should be allocated, in that case
! ! first element will be placed at `Meshobj % elem( offset + 1 )`. Therefore,
! ! there should be sufficient space in `Meshobj` to accomodate all new
! ! coming elements
! !
! ! Note that this is just a wrapper for a method defined in
! ! [[MSHFile_::getelements]]

! MODULE SUBROUTINE msh_getelements_2c( obj, Dom,indx,XiDim,FEobj,Offset )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   CLASS( Domain_ ), INTENT( INOUT ), TARGET :: Dom
!   INTEGER( I4B ), INTENT( IN ) :: indx
!   INTEGER( I4B ), INTENT( IN ) :: XiDim
!   CLASS( Element_ ), INTENT( IN ) :: FEobj
!   INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: Offset
! END SUBROUTINE msh_getelements_2c
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                getElements@ElementsMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This subroutine returns the mesh of elements

! !> authors: Dr. Vikas Sharma
! !
! ! This subroutine returns the mesh of elements; it applies two levels of
! ! filter
! !
! ! - For `Xidim=nsd` it returns all cell elements
! ! - For `Xidim=nsd-1` it returns all facet elements
! ! - For `Xidim=nsd-2` it returns all line elements
! ! - For `Xidim=nsd-3` it returns all the point elements
! !
! ! @note
! ! If `offset` is present then `Meshobj` should be allocated, in that case
! ! first element will be placed at `Meshobj % elem( offset + 1 )`. Therefore,
! ! there should be sufficient space in `Meshobj` to accomodate all new
! ! coming elements
! ! @endnote

! MODULE SUBROUTINE msh_getelements_3( obj, Meshobj, XiDim, Tag, FEobj,&
!   & Offset )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   CLASS( Mesh_ ), INTENT( INOUT ), TARGET :: Meshobj
!   INTEGER( I4B ), INTENT( IN ) :: XiDim, Tag( : )
!   CLASS( Element_ ), INTENT( IN ) :: FEobj
!   INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: Offset
! END SUBROUTINE msh_getelements_3
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                getElements@ElementsMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This subroutine build a [[mesh_]] in [[domain_]] by using [[MSHFile_]]

! !> authors: Dr. Vikas Sharma
! !
! ! This subroutine returns the mesh of elements; it applies two levels of
! ! filter
! !
! ! - For `Xidim=nsd` it returns all cell elements
! ! - For `Xidim=nsd-1` it returns all facet elements
! ! - For `Xidim=nsd-2` it returns all line elements
! ! - For `Xidim=nsd-3` it returns all the point elements
! !
! ! @note
! ! If `offset` is present then `Meshobj` should be allocated, in that case
! ! first element will be placed at `Meshobj % elem( offset + 1 )`. Therefore,
! ! there should be sufficient space in `Meshobj` to accomodate all new
! ! coming elements
! ! @endnote
! !
! ! Note that this is just a wrapper for a method defined in
! ! [[MSHFile_::getelements]]

! MODULE SUBROUTINE msh_getelements_3c( obj, Dom, Indx, XiDim, Tag, &
!   & FEobj, Offset )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   CLASS( Domain_ ), INTENT( INOUT ), TARGET :: Dom
!   INTEGER( I4B ), INTENT( IN ) :: Indx
!   INTEGER( I4B ), INTENT( IN ) :: XiDim, Tag( : )
!   CLASS( Element_ ), INTENT( IN ) :: FEobj
!   INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: Offset
! END SUBROUTINE msh_getelements_3c
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                getElements@ElementsMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This subroutine returns the mesh of elements

! !> authors: Dr. Vikas Sharma
! !
! ! This subroutine returns the mesh of elements; it applies two levels of
! ! filter
! !
! ! - For `Xidim=nsd` it returns all cell elements
! ! - For `Xidim=nsd-1` it returns all facet elements
! ! - For `Xidim=nsd-2` it returns all line elements
! ! - For `Xidim=nsd-3` it returns all the point elements
! !
! ! @note
! ! If `offset` is present then `Meshobj` should be allocated, in that case
! ! first element will be placed at `Meshobj % elem( offset + 1 )`. Therefore,
! ! there should be sufficient space in `Meshobj` to accomodate all new
! ! coming elements
! ! @endnote

! MODULE SUBROUTINE msh_getelements_4( obj, Meshobj, XiDim, TagNames, &
!   & FEobj, Offset )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   CLASS( Mesh_ ), INTENT( INOUT ), TARGET :: Meshobj
!   INTEGER( I4B ), INTENT( IN ) :: XiDim
!   TYPE( String ), INTENT( IN ) :: TagNames( : )
!   CLASS( Element_ ), INTENT( IN ) :: FEobj
!   INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: Offset
! END SUBROUTINE msh_getelements_4
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                             getElements@ElementsMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This subroutine build a [[mesh_]] in [[domain_]] by using [[MSHFile_]]

! !> authors: Dr. Vikas Sharma
! !
! ! This subroutine returns the mesh of elements; it applies two levels of
! ! filter
! !
! ! - For `Xidim=nsd` it returns all cell elements
! ! - For `Xidim=nsd-1` it returns all facet elements
! ! - For `Xidim=nsd-2` it returns all line elements
! ! - For `Xidim=nsd-3` it returns all the point elements
! !
! ! @note
! ! If `offset` is present then `Meshobj` should be allocated, in that case
! ! first element will be placed at `Meshobj % elem( offset + 1 )`. Therefore,
! ! there should be sufficient space in `Meshobj` to accomodate all new
! ! coming elements
! ! @endnote
! !
! ! Note that this is just a wrapper for a method defined in
! ! [[MSHFile_::getelements]]

! MODULE SUBROUTINE msh_getelements_4c( obj, Dom, Indx, XiDim, TagNames, &
!   & FEobj, Offset )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   CLASS( Domain_ ), INTENT( INOUT ), TARGET :: Dom
!   INTEGER( I4B ), INTENT( IN ) :: Indx
!   INTEGER( I4B ), INTENT( IN ) :: XiDim
!   TYPE( String ), INTENT( IN ) :: TagNames( : )
!   CLASS( Element_ ), INTENT( IN ) :: FEobj
!   INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: Offset
! END SUBROUTINE msh_getelements_4c
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                              getElements@ElementsMethods
! !----------------------------------------------------------------------------

! INTERFACE
! !! This subroutine initiate [[domain_]] by reading gmshMesh file

! !> authors: Dr. Vikas Sharma
! !
! ! This subroutine initiate [[domain_]] by reading gmshMesh file
! ! This is a high level routine
! !
! ! - It gets all informatio from [[MSHFile_]] and allocate `obj %  omega`
! ! and `obj  % boundary`

! MODULE SUBROUTINE dom_init_from_gmshMesh( mshobj, obj, facetmesh )
!   CLASS( MSHFile_ ), INTENT( IN ) :: mshobj
!   CLASS( Domain_ ), INTENT( INOUT ) :: obj
!   TYPE( String ), OPTIONAL, INTENT( IN ) ::  facetmesh( :, : )
! END SUBROUTINE dom_init_from_gmshMesh
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                      WriteMesh@Postprocess
! !----------------------------------------------------------------------------

! INTERFACE
! MODULE SUBROUTINE msh_write_mesh( obj, Path, Filename, Extension, &
!   & Nodes )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   CHARACTER( LEN = * ), INTENT( IN ) :: Path
!   CHARACTER( LEN = * ), INTENT( IN ) :: FileName
!   CHARACTER( LEN = * ), INTENT( IN ) :: Extension
!   REAL( DFP ), INTENT( IN ) :: Nodes(:, :)
! END SUBROUTINE msh_write_mesh
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                  WriteNodeData@PostProcess
! !----------------------------------------------------------------------------

! INTERFACE
! !! This subroutine writes the node data information in a msh file format

! !> authors: Dr. Vikas Sharma
! !
! ! This subroutine writes the nodal values of a variable `x` into msh file
! !
! ! - `name` is the name of physical variable whose dof will be printed
! ! - The subroutine will decided the nature of physical variable and
! ! and write in msh file accordingly
! ! - The subroutine search for this name in [[dof_]] and if this name is
! ! is not present the subroutine writes nothing

! MODULE SUBROUTINE msh_write_nodedata_1( obj, x, dofobj, name, indx, &
!   & local_nptrs, nodes )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   REAL( DFP ), INTENT( IN ) :: x( : )
!   TYPE( DOF_ ), INTENT( IN ) :: dofobj
!   INTEGER( I4B ), INTENT( IN ) :: indx( : )
!   INTEGER( I4B ), INTENT( IN ) :: local_nptrs( : )
!   CHARACTER( LEN = 1 ), INTENT( IN ) :: name
!   REAL( DFP ), OPTIONAL, INTENT( IN ) :: nodes( :, : )
! END SUBROUTINE msh_write_nodedata_1
! END INTERFACE

! !----------------------------------------------------------------------------
! !                                                  WriteNodeData@PostProcess
! !----------------------------------------------------------------------------

! INTERFACE
! !! This subroutine writes the node data information in a gmshMesh file format

! !> authors: Dr. Vikas Sharma
! !
! ! This subroutine writes the nodal values of a variable `x` into gmshMesh file
! !
! ! - It will write all the physical variables in vtk file
! ! - It calls [[msh_write_nodedata_2]] subroutine internally

! MODULE SUBROUTINE msh_write_nodedata_2( obj, x, dofobj, indx, &
!   & local_nptrs, nodes )
!   CLASS( MSHFile_ ), INTENT( IN ) :: obj
!   REAL( DFP ), INTENT( IN ) :: x( : )
!   TYPE( DOF_ ), INTENT( IN ) :: dofobj
!   INTEGER( I4B ), INTENT( IN ) :: indx( : )
!   INTEGER( I4B ), INTENT( IN ) :: local_nptrs( : )
!   REAL( DFP ), OPTIONAL, INTENT( IN ) :: nodes( :, : )
! END SUBROUTINE msh_write_nodedata_2
! END INTERFACE

! !----------------------------------------------------------------------------
! !
! !----------------------------------------------------------------------------

! INTERFACE msh_Pointer
!   MODULE PROCEDURE msh_constructor_1
! END INTERFACE msh_Pointer

! PUBLIC :: msh_Pointer

! !----------------------------------------------------------------------------
! !
! !----------------------------------------------------------------------------

! CONTAINS
! !-----------------------------------------------------------------------------
! !                                                      msh_constructor_1
! !-----------------------------------------------------------------------------

! FUNCTION msh_constructor_1( Path, FileName, Extension, NSD) RESULT(obj)
!     ! Define intent of dummy variables
!     CLASS( MSHFile_ ), POINTER :: obj
!     CHARACTER( LEN = * ), INTENT( IN ) :: FileName
!     CHARACTER( LEN = * ), INTENT( IN ), OPTIONAL :: Extension, Path
!     INTEGER( I4B ), INTENT( IN ) :: NSD

!     ALLOCATE( obj )
!     CALL obj % Initiate( Path, FileName, Extension, NSD )

! END FUNCTION msh_constructor_1

END MODULE MSHFile_Class
