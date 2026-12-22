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

MODULE GmshEarthenDamMesh2_Class
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: math => TypeMathOpt
USE String_Class, ONLY: String
USE ExceptionHandler_Class, ONLY: e
USE Tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
USE Gmsh_Class, ONLY: Gmsh_
USE GmshPoint_Class, ONLY: GmshPointPointer_
USE GmshLine_Class, ONLY: GmshLinePointer_
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurfacePointer_
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroupPointer_
IMPLICIT NONE

PRIVATE
PUBLIC :: GmshEarthenDamMesh2_
PUBLIC :: GmshEarthenDamMesh2Pointer_
PUBLIC :: TypeGmshEarthenDamMesh2Opt

!----------------------------------------------------------------------------
!                                                    GmshEarthenDamMesh2Opt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-22
! summary: Options type of `GmshEarthenDamMesh2_`
!
! This type has no components.
! The parameter `TypeGmshEarthenDamMesh2Opt` is the sole instance of it.

TYPE :: GmshEarthenDamMesh2Opt_
END TYPE GmshEarthenDamMesh2Opt_

!----------------------------------------------------------------------------
!                                                 TypeGmshEarthenDamMesh2Opt
!----------------------------------------------------------------------------

TYPE(GmshEarthenDamMesh2Opt_), PARAMETER :: TypeGmshEarthenDamMesh2Opt = &
                                            GmshEarthenDamMesh2Opt_()

!----------------------------------------------------------------------------
!                                                      GmshEarthenDamMesh2_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-03
! summary:  The data type to create a mesh of an earthen dam by using Gmsh
!
! The type holds the geometry of a two-dimensional cross section of an
! earthen dam. The geometry consists of points, lines, plane surfaces
! and physical groups. Call `ImportFromToml` to fill the geometry from a
! toml file. Call `Generate` to create the mesh and write it to a file.
!
! Examples
!
! - [test 1](|classes|GmshEarthenDamMesh2/examples/Generate_test_1.F90)
!   imports the geometry from a toml file and generates the mesh

TYPE :: GmshEarthenDamMesh2_
  PRIVATE
  LOGICAL(LGT) :: recombineAll = math%no
  !! If true, Gmsh recombines the surfaces into quadrangles.
  !! The toml key is `recombineAll`; the default is `.FALSE.`.
  TYPE(String) :: filename
  !! Name of the mesh file to write.
  !! The toml key is `filename`; the default is `EarthenDamMesh2.msh`.
  TYPE(GmshPointPointer_), ALLOCATABLE :: points(:)
  !! points of the dam; toml key `point`
  TYPE(GmshLinePointer_), ALLOCATABLE :: lines(:)
  !! lines joining the points; toml key `line`
  TYPE(GmshPlaneSurfacePointer_), ALLOCATABLE :: surfaces(:)
  !! plane surfaces bounded by lines; toml key `planeSurface`
  TYPE(GmshPhysicalGroupPointer_), ALLOCATABLE :: physicalGroups(:)
  !! physical groups; toml key `physicalGroup`

CONTAINS
  PRIVATE

  !@Methods
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Resets the object
  FINAL :: obj_Final
  !! Frees the geometry when the object goes out of scope
  PROCEDURE, PUBLIC, PASS(obj) :: Generate => obj_Generate
  !! Generate the model and the mesh
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content

  !@TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import obj from toml table
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import obj from toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Generic method for importing obj from toml
END TYPE GmshEarthenDamMesh2_

!----------------------------------------------------------------------------
!                                                 GmshEarthenDamMesh2Pointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-26
! summary: Pointer to `GmshEarthenDamMesh2_`
!
! The component `ptr` points to a `GmshEarthenDamMesh2_` object.
! It is `NULL()` by default.
! Use this type to build arrays of pointers.

TYPE :: GmshEarthenDamMesh2Pointer_
  CLASS(GmshEarthenDamMesh2_), POINTER :: ptr => NULL()
  !! pointer to the mesh object
END TYPE GmshEarthenDamMesh2Pointer_

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-04
! summary:  Resets the mesh object
!
! This routine brings the object back to the state of a new object.
! It sets `recombineAll` to `.FALSE.` and clears `filename`.
! It frees every point, line, plane surface and physical group, then
! deallocates their arrays. The object can then be imported again.
!
! Changes:
!   - 2026-12-22: frees the geometry and sets `recombineAll` to
!     `.FALSE.`. Before, it kept the arrays and their targets and set
!     `recombineAll` to `.TRUE.`, so a second import failed (#1017).
!
! Examples
!
! - [test 1](|classes|GmshEarthenDamMesh2/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(GmshEarthenDamMesh2_), INTENT(INOUT) :: obj
    !! the mesh object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Final@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-22
! summary: Finalizer of `GmshEarthenDamMesh2_`
!
! Calls [[obj_Deallocate]], so the geometry is freed when the object
! goes out of scope (#1017).

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(GmshEarthenDamMesh2_), INTENT(INOUT) :: obj
    !! the mesh object
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Generate@GenerateMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-03
! summary: Generates the two-dimensional mesh and writes it to a file
!
! The routine does these steps in order.
!
! 1. It adds the points, lines and plane surfaces to the Gmsh model.
! 2. It synchronizes the model.
! 3. It adds the physical groups.
! 4. It sets the Gmsh option `Mesh.SaveAll` to 1, so that Gmsh saves
!    all elements, including those outside physical groups.
! 5. It sets the Gmsh option `Mesh.RecombineAll` to 1 if `recombineAll`
!    is true, else to 0. With 1, Gmsh recombines the triangles of the
!    surfaces into quadrangles.
! 6. It generates the mesh in two dimensions.
! 7. It writes the mesh to the file named by `filename`.
!
! The routine skips unassociated pointers in the geometry arrays.
!
! Changes:
!   - 2026-12-22: `recombineAll` sets `Mesh.RecombineAll`. Before, the
!     routine ignored it and the mesh had only triangles (#1019).
!
! @note
! Initialize `gmsh` before you call this routine.
! @endnote
!
! Examples
!
! - [test 1](|classes|GmshEarthenDamMesh2/examples/Generate_test_1.F90)
! - [test 2](|classes|GmshEarthenDamMesh2/examples/Generate_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Generate(obj, gmsh)
    CLASS(GmshEarthenDamMesh2_), INTENT(inout) :: obj
    !! the mesh object that holds the geometry
    CLASS(Gmsh_), INTENT(INOUT) :: gmsh
    !! the Gmsh instance that builds the model and the mesh
  END SUBROUTINE obj_Generate
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-04
! summary:  Displays the content of the object
!
! The routine shows `msg`, then `recombineAll`, `filename`, and each
! point, line, surface and physical group. For each array it first
! shows whether the array has memory allocated. For each entry it shows
! whether the pointer has a target.
!
! Changes:
!   - 2026-12-22: shows `msg` first, as the other Gmsh classes do.
!     Before, the routine ignored it (#1018).
!
! Examples
!
! - [test 1](|classes|GmshEarthenDamMesh2/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(GmshEarthenDamMesh2_), INTENT(inout) :: obj
    !! the mesh object
    CHARACTER(*), INTENT(IN) :: msg
    !! message to show before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file; the default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-20
! summary: Imports the object from a toml table
!
! This routine first resets `obj`. Then it reads these keys from `table`.
!
! - `recombineAll`: logical, the default is `.FALSE.`
! - `filename`: string, the default is `"EarthenDamMesh2.msh"`
! - `point`: array of tables, one per point
! - `line`: array of tables, one per line
! - `planeSurface`: array of tables, one per plane surface
! - `physicalGroup`: array of tables, one per physical group
!
! Examples
!
! - [test 2](|classes|GmshEarthenDamMesh2/examples/ImportFromToml_test_2.F90)
!
! See also: [[GmshEarthenDamMesh2_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(GmshEarthenDamMesh2_), INTENT(INOUT) :: obj
    !! the mesh object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the keys listed above
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Imports the object from a toml file
!
! This routine reads the toml file, finds the table `tomlName` and
! imports the object from it. The data comes from `afile` or from
! the file named `filename`.
! If `printToml` is true, the routine prints the table to the screen
! before it imports the object.
!
! Changes:
!   - 2026-12-22: `printToml` prints the table. Before, the routine
!     ignored it (#1019).
!
! Examples
!
! - [test 1](|classes|GmshEarthenDamMesh2/examples/ImportFromToml_test_1.F90)
! - [test 3](|classes|GmshEarthenDamMesh2/examples/ImportFromToml_test_3.F90)
!
! See also: [[GmshEarthenDamMesh2_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(GmshEarthenDamMesh2_), INTENT(INOUT) :: obj
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the table in the toml file, for example `dam`
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! open text file that holds the toml data
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file. The routine opens it, reads it and
    !! closes it.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print the table to the screen.
    !! Default: false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE GmshEarthenDamMesh2_Class
