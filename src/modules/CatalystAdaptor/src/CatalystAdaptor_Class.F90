! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
! Vikas Sharma, Ph.D., vickysharma0812@gmail.com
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

MODULE CatalystAdaptor_Class
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP, I4B, LGT
USE ScalarField_Class, ONLY: ScalarField_
USE String_Class, ONLY: String
USE VectorField_Class, ONLY: VectorField_
USE tomlf, ONLY: toml_table
IMPLICIT NONE
PRIVATE

PUBLIC :: CatalystAdaptor_

!----------------------------------------------------------------------------
!                                                           CatalystAdaptor_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-19
! summary: Adaptor for ParaView Catalyst (in situ visualization)
!
! This type sends a mesh and nodal fields to ParaView Catalyst 2 while
! the simulation runs. It sends them as a Conduit Mesh Blueprint on the
! channel `grid` by default.
!
! The blueprint holds these items.
!
! - `coordsets/coords`: explicit coordinates `x`, `y` and `z`.
! - `topologies/mesh`: an unstructured mesh of linear triangles,
!   quadrilaterals, tetrahedra or hexahedra.
! - `fields/<name>`: one entry for each field set by `SetField`.
!   The values live on the vertices. Vector fields have the three
!   components `x`, `y` and `z`. Scalar fields have one component.
!
! The type gives the coordinates, connectivity and field values to
! Catalyst as external arrays. Catalyst does not copy them. The object
! keeps these arrays until you call `Deallocate`.
!
! The mesh must have a single cell type.
!
! Use the type in these steps.
!
! 1. Call `ImportFromToml` to read the options.
! 2. Call `Initiate` with the mesh, when `obj%isActive` is true.
! 3. In every time step, call `SetField` for each field.
!    Then call `Execute`.
! 4. At the end of the simulation, call `Finalize`.
!
! @note
! Catalyst needs a library build with `USE_CATALYST`.
! Without it, `ImportFromToml` sets `isActive` to false and the other
! methods do nothing.
! @endnote
!
! Examples
!
! - [test 1](|classes|CatalystAdaptor/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|CatalystAdaptor/examples/Initiate_test_1.F90)
! - [test 3](|classes|CatalystAdaptor/examples/SetField_test_1.F90)
!
! See also: [[CatalystAdaptor_:ImportFromToml]],
! [[CatalystAdaptor_:Initiate]]

TYPE :: CatalystAdaptor_
  LOGICAL(LGT) :: isActive = math%no, isInit = math%no
  !! `isActive`: true if the config requests catalyst
  !! `isInit`: true after catalyst has started
  INTEGER(I4B) :: frequency = math%one_i, nPoints = math%zero_i, &
                  nCells = math%zero_i, nne = math%zero_i, &
                  nFields = math%zero_i
  !! `frequency`: run catalyst every `frequency` time steps.
  !! `nPoints`: number of points (vertex nodes) in the mesh.
  !! `nCells`: number of cells in the mesh.
  !! `nne`: number of nodes in a cell (same for all cells).
  !! `nFields`: number of fields set by `SetField`.
  TYPE(String) :: implementation, searchPath, channelName, shape
  !! `implementation`: name of catalyst implementation (paraview)
  !! `searchPath`: directory of `libcatalyst-<implementation>.so`
  !! `channelName`: channel name, as `registrationName` in the script
  !! `shape`: blueprint shape name of cells
  TYPE(String), ALLOCATABLE :: scripts(:)
  !! catalyst python scripts
  TYPE(String), ALLOCATABLE :: envNames(:), envValues(:)
  !! environment variables set before catalyst starts.
  !! They pass options to the python scripts.
  TYPE(String), ALLOCATABLE :: fieldNames(:)
  !! names of fields set by `SetField`
  INTEGER(I4B), ALLOCATABLE :: fieldNComp(:)
  !! number of components of fields set by `SetField`
  !! 3 for vector fields, 1 for scalar fields
  REAL(DFP), ALLOCATABLE :: x(:), y(:), z(:)
  !! coordinates of points
  INTEGER(I4B), ALLOCATABLE :: conn(:)
  !! connectivity (zero based, VTK node ordering)
  REAL(DFP), ALLOCATABLE :: fieldValue(:, :, :)
  !! field values, shape = (`nPoints`, 3, `nFields`)
  !! scalar fields use the first component
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml => obj_ImportFromToml
  !! Import options from toml table [<table>.catalyst]
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Build mesh data and initialize catalyst
  PROCEDURE, PASS(obj) :: SetField1 => obj_SetField1
  !! Set (copy) the vertex values of a nodal vector field
  PROCEDURE, PASS(obj) :: SetField2 => obj_SetField2
  !! Set (copy) the vertex values of a nodal scalar field
  GENERIC, PUBLIC :: SetField => SetField1, SetField2
  PROCEDURE, PUBLIC, PASS(obj) :: Execute => obj_Execute
  !! Send the mesh and fields to catalyst
  PROCEDURE, PUBLIC, PASS(obj) :: Finalize => obj_Finalize
  !! Finalize catalyst
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Finalize catalyst (if needed) and deallocate data
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content
END TYPE CatalystAdaptor_

!----------------------------------------------------------------------------
!                                                    ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-19
! summary: Import catalyst options from toml
!
! Reads the Catalyst options from the subtable `catalyst` of `table`.
! First it calls `Deallocate`, so it discards the old data.
!
! If `table` has no `catalyst` subtable, the routine reads nothing and
! `isActive` stays false.
!
! The subtable can hold these keys.
!
! - `isActive`: default is false. Set it to true to start Catalyst.
! - `scripts`: array of Python script paths. It is a required key when
!   `isActive` is true. If it is missing, the routine raises an error
!   and sets `isActive` to false, so `Initiate` does not start Catalyst.
! - `implementation`: default is `"paraview"`.
! - `searchPath`: default is `"/usr/lib/catalyst"`.
! - `channelName`: default is `"grid"`.
! - `frequency`: default is 1. Smaller values become 1.
! - `env`: optional subtable of environment variables.
!   Every value must be a string.
!
! ```toml
! [kernel.catalyst]
! isActive = true
! scripts = ["./catalyst_live.py"]
! implementation = "paraview"
! searchPath = "/usr/lib/catalyst"
! frequency = 1
! channelName = "grid"
!
! [kernel.catalyst.env]
! CATALYST_PROBES = "0.5,30,0;0.5,15,0"
! CATALYST_EXPORT_DIR = "./results/catalyst"
! ```
!
! @note
! If you build the library without `USE_CATALYST`, the routine raises a
! warning and sets `isActive` to false.
! @endnote
!
! Changes:
!   - 2026-12-22: sets `isActive` to false when `scripts` is missing.
!     `Initiate` read the scripts before and crashed (#1190).
!   - 2026-12-22: `isActive` is false by default, as in the type. It was
!     true before (#1930).
!
! Examples
!
! - [test 1](|classes|CatalystAdaptor/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|CatalystAdaptor/examples/ImportFromToml_test_2.F90)
! - [test 3](|classes|CatalystAdaptor/examples/ImportFromToml_test_3.F90)
!
! See also: [[CatalystAdaptor_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml(obj, table)
    CLASS(CatalystAdaptor_), INTENT(INOUT) :: obj
    !! the adaptor
    TYPE(toml_table), INTENT(INOUT) :: table
    !! parent table, for example `kernel`; it holds the `catalyst` subtable
  END SUBROUTINE obj_ImportFromToml
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Initiate@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-19
! summary: Build coordinates and connectivity, and initialize catalyst
!
! Prepares the mesh data and starts Catalyst. If `obj%isActive` is
! false, the routine does nothing.
!
! 1. Copy the node coordinates and the cell connectivity of `mesh`.
! 2. Set the environment variables given in `env`.
! 3. Load the Python scripts and start Catalyst.
!
! If Catalyst fails to start, the routine raises an error and
! `obj%isInit` stays false.
!
! `obj%isActive` is public. If a program sets it to true without
! `scripts`, a debug build raises an error and the routine returns.
! Use `ImportFromToml` to set the options.
!
! @note
! The mesh must have a single cell type. That type must be a linear
! triangle, quadrilateral, tetrahedron or hexahedron. Otherwise the
! routine raises an error.
! @endnote
!
! Changes:
!   - 2026-12-22: a debug error when `isActive` is true and `scripts` is
!     not allocated. The routine crashed before (#1930).
!
! Examples
!
! - [test 1](|classes|CatalystAdaptor/examples/Initiate_test_1.F90)
! - [test 2](|classes|CatalystAdaptor/examples/Initiate_test_2.F90)
!
! See also: [[CatalystAdaptor_:ImportFromToml]],
! [[CatalystAdaptor_:Execute]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, mesh)
    CLASS(CatalystAdaptor_), INTENT(INOUT) :: obj
    !! the adaptor
    CLASS(AbstractMesh_), INTENT(INOUT) :: mesh
    !! mesh to send to Catalyst
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetField@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-22
! summary: Set the vertex values of a nodal vector field
!
! Copies the values of `field` at the vertices of the mesh.
! The next `Execute` sends them to Catalyst under the name `name`.
!
! The first call with a new `name` adds a field to the adaptor.
! Later calls with the same `name` overwrite its values. Do not use the
! same `name` for a vector field and a scalar field: a debug build
! raises an error, and the field keeps the number of components of its
! first call.
!
! If Catalyst has not started, the routine does nothing.
!
! Changes:
!   - 2026-12-22: a debug error when `name` was used with another number
!     of components (#1191).
!
! Examples
!
! - [test 1](|classes|CatalystAdaptor/examples/SetField_test_1.F90)
! - [test 2](|classes|CatalystAdaptor/examples/SetField_test_2.F90)
!
! See also: [[CatalystAdaptor_:Execute]]

INTERFACE
  MODULE SUBROUTINE obj_SetField1(obj, name, field)
    CLASS(CatalystAdaptor_), INTENT(INOUT) :: obj
    !! the adaptor
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field in Catalyst
    CLASS(VectorField_), INTENT(INOUT) :: field
    !! nodal vector field; Catalyst gets three components
  END SUBROUTINE obj_SetField1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetField@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-23
! summary: Set the vertex values of a nodal scalar field
!
! Copies the values of the scalar `field` at the vertices of the mesh.
! The next `Execute` sends them to Catalyst under the name `name`, as a
! field with one component.
!
! The first call with a new `name` adds a field to the adaptor.
! Later calls with the same `name` overwrite its values. Do not use the
! same `name` for a vector field and a scalar field: a debug build
! raises an error, and the field keeps the number of components of its
! first call.
!
! If Catalyst has not started, the routine does nothing.
!
! Changes:
!   - 2026-12-22: a debug error when `name` was used with another number
!     of components (#1191).
!
! Examples
!
! - [test 1](|classes|CatalystAdaptor/examples/SetField_test_1.F90)
! - [test 2](|classes|CatalystAdaptor/examples/SetField_test_2.F90)
!
! See also: [[CatalystAdaptor_:Execute]]

INTERFACE
  MODULE SUBROUTINE obj_SetField2(obj, name, field)
    CLASS(CatalystAdaptor_), INTENT(INOUT) :: obj
    !! the adaptor
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field in Catalyst
    CLASS(ScalarField_), INTENT(INOUT) :: field
    !! nodal scalar field; Catalyst gets one component
  END SUBROUTINE obj_SetField2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Execute@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-19
! summary: Send mesh and fields to catalyst
!
! Sends the mesh and all fields set by `SetField` to Catalyst, which
! runs its Python scripts.
!
! Catalyst runs if `MOD(timestep, obj%frequency) == 0`.
! If Catalyst has not started, the routine does nothing.
!
! If Catalyst reports a failure, the routine raises a warning.
!
! Examples
!
! - [test 1](|classes|CatalystAdaptor/examples/Initiate_test_1.F90)
!   Test 2 calls `Execute` on an inactive adaptor.
!
! See also: [[CatalystAdaptor_:SetField]]

INTERFACE
  MODULE SUBROUTINE obj_Execute(obj, timestep, time)
    CLASS(CatalystAdaptor_), INTENT(INOUT) :: obj
    !! the adaptor
    INTEGER(I4B), INTENT(IN) :: timestep
    !! current time step number
    REAL(DFP), INTENT(IN) :: time
    !! current simulation time
  END SUBROUTINE obj_Execute
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Finalize@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-13
! summary: Finalize catalyst
!
! Stops Catalyst and sets `obj%isInit` to false.
! If Catalyst has not started, the routine does nothing.
!
! If Catalyst reports a failure, the routine raises a warning.
!
! Examples
!
! - [test 1](|classes|CatalystAdaptor/examples/Initiate_test_1.F90)
!   Test 3 calls `Finalize` on an inactive adaptor.
!
! See also: [[CatalystAdaptor_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Finalize(obj)
    CLASS(CatalystAdaptor_), INTENT(INOUT) :: obj
    !! the adaptor
  END SUBROUTINE obj_Finalize
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-13
! summary: Finalize catalyst and deallocate the data
!
! Calls `Finalize`, then resets all options and deallocates all arrays
! of the object. Afterwards `obj%isActive` is false.
!
! Examples
!
! - [test 1](|classes|CatalystAdaptor/examples/Deallocate_test_1.F90)
!
! See also: [[CatalystAdaptor_:Finalize]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(CatalystAdaptor_), INTENT(INOUT) :: obj
    !! the adaptor
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Display@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-13
! summary: Display the content of the object
!
! Prints `msg`, then `isActive` and `isInit`.
! If `isActive` is true, it also prints the options, the scripts and
! the environment variables.
! If `isInit` is also true, it prints the number of points and cells,
! the cell shape and the fields.
!
! Examples
!
! - [test 1](|classes|CatalystAdaptor/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(CatalystAdaptor_), INTENT(IN) :: obj
    !! the adaptor
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output; default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

END MODULE CatalystAdaptor_Class
