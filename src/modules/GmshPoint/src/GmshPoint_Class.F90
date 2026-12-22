! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

MODULE GmshPoint_Class
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Gmsh_Class, ONLY: Gmsh_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE
PUBLIC :: GmshPoint_
PUBLIC :: GmshPointPointer_
PUBLIC :: GmshPointImportFromToml

!----------------------------------------------------------------------------
!                                                                  GmshPoint_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-26
! summary: A point of a Gmsh geometry
!
! `GmshPoint_` holds the data of one point of a Gmsh geometry.
! It stores the coordinates, the target mesh size and the index (tag).
! You can set a point by hand, or read it from a toml file.
! It can then create the point in a Gmsh model.
!
! The components are private. Use the `Set*` and `Get*` methods.
!
! A new point is at the origin, with `meshSize = 0` and `indx = 0`.
! Both values 0 leave the choice to Gmsh: no mesh size constraint at
! the point, and a tag chosen by Gmsh. These are also the defaults of
! the toml import.
!
! Changes:
!   - 2026-12-22: the defaults of `meshSize` and `indx` are 0, as in the
!     toml import. Before, they were 1, so two new points both claimed
!     tag 1 in Gmsh (#963).
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/Initiate_test_1.F90)
! - [test 2](|classes|GmshPoint/examples/CreateGmshModel_test_2.F90)
!
! See also: [[GmshPointPointer_]], [[GmshPointImportFromToml]]

TYPE :: GmshPoint_
  PRIVATE
  REAL(DFP) :: x = math%zero
  !! x coordinate, default 0
  REAL(DFP) :: y = math%zero
  !! y coordinate, default 0
  REAL(DFP) :: z = math%zero
  !! z coordinate, default 0
  REAL(DFP) :: meshSize = math%zero
  !! target element size near the point, default 0
  !! The value 0 adds no mesh size constraint at the point.
  INTEGER(I4B) :: indx = math%zero_i
  !! index (tag) of the point, default 0
  !! The value 0 asks Gmsh to choose the tag.

CONTAINS

  ! @Methods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Sets all the data of the point
  PROCEDURE, PUBLIC, PASS(obj) :: SetX => obj_SetX
  !! Sets the x coordinate
  PROCEDURE, PUBLIC, PASS(obj) :: SetY => obj_SetY
  !! Sets the y coordinate
  PROCEDURE, PUBLIC, PASS(obj) :: SetZ => obj_SetZ
  !! Sets the z coordinate
  PROCEDURE, PUBLIC, PASS(obj) :: SetMeshSize => obj_SetMeshSize
  !! Sets the mesh size
  PROCEDURE, PUBLIC, PASS(obj) :: SetIndx => obj_SetIndx
  !! Sets the index
  PROCEDURE, PUBLIC, PASS(obj) :: GetX => obj_GetX
  !! Returns the x coordinate
  PROCEDURE, PUBLIC, PASS(obj) :: GetY => obj_GetY
  !! Returns the y coordinate
  PROCEDURE, PUBLIC, PASS(obj) :: GetZ => obj_GetZ
  !! Returns the z coordinate
  PROCEDURE, PUBLIC, PASS(obj) :: GetMeshSize => obj_GetMeshSize
  !! Returns the mesh size
  PROCEDURE, PUBLIC, PASS(obj) :: GetIndx => obj_GetIndx
  !! Returns the index
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Prints the point

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Reads the point from a toml table
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Reads the point from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Reads the point from a toml table or file

  ! @GmshMethods
  PROCEDURE, PUBLIC, PASS(obj) :: CreateGmshModel => obj_CreateGmshModel
  !! Adds the point to a Gmsh model

END TYPE GmshPoint_

!----------------------------------------------------------------------------
!                                                          GmshPointPointer_
!----------------------------------------------------------------------------

TYPE :: GmshPointPointer_
  CLASS(GmshPoint_), POINTER :: ptr => NULL()
END TYPE GmshPointPointer_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Initiate a gmsh point
!
! Sets the coordinates, mesh size and index of the point.
! The point is ready to use after this call.
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/Initiate_test_1.F90)
!
! See also: [[obj_SetX]], [[obj_SetMeshSize]], [[obj_SetIndx]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, x, y, z, meshSize, indx)
    CLASS(GmshPoint_), INTENT(INOUT) :: obj
    !! the gmsh point
    REAL(DFP), INTENT(IN) :: x, y, z, meshSize
    !! `x`, `y` and `z` are the coordinates of the point.
    !! `meshSize` is the target element size near the point.
    INTEGER(I4B), INTENT(IN) :: indx
    !! index (tag) of the point
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                               SetX@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set the x coordinate
!
! Sets the x coordinate of the point.
! The other data of the point do not change.
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/SetX_test_1.F90)
!
! See also: [[obj_GetX]]

INTERFACE
  MODULE SUBROUTINE obj_SetX(obj, x)
    CLASS(GmshPoint_), INTENT(INOUT) :: obj
    !! the gmsh point
    REAL(DFP), INTENT(IN) :: x
    !! new x coordinate
  END SUBROUTINE obj_SetX
END INTERFACE

!----------------------------------------------------------------------------
!                                                               SetY@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set the y coordinate
!
! Sets the y coordinate of the point.
! The other data of the point do not change.
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/SetY_test_1.F90)
!
! See also: [[obj_GetY]]

INTERFACE
  MODULE SUBROUTINE obj_SetY(obj, y)
    CLASS(GmshPoint_), INTENT(INOUT) :: obj
    !! the gmsh point
    REAL(DFP), INTENT(IN) :: y
    !! new y coordinate
  END SUBROUTINE obj_SetY
END INTERFACE

!----------------------------------------------------------------------------
!                                                               SetZ@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set the z coordinate
!
! Sets the z coordinate of the point.
! The other data of the point do not change.
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/SetZ_test_1.F90)
!
! See also: [[obj_GetZ]]

INTERFACE
  MODULE SUBROUTINE obj_SetZ(obj, z)
    CLASS(GmshPoint_), INTENT(INOUT) :: obj
    !! the gmsh point
    REAL(DFP), INTENT(IN) :: z
    !! new z coordinate
  END SUBROUTINE obj_SetZ
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetMeshSize@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set the mesh size
!
! Sets the target element size near the point.
! The other data of the point do not change.
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/SetMeshSize_test_1.F90)
!
! See also: [[obj_GetMeshSize]]

INTERFACE
  MODULE SUBROUTINE obj_SetMeshSize(obj, meshSize)
    CLASS(GmshPoint_), INTENT(INOUT) :: obj
    !! the gmsh point
    REAL(DFP), INTENT(IN) :: meshSize
    !! new mesh size
  END SUBROUTINE obj_SetMeshSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetIndx@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set the index
!
! Sets the index (tag) of the point.
! The other data of the point do not change.
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/SetIndx_test_1.F90)
!
! See also: [[obj_GetIndx]]

INTERFACE
  MODULE SUBROUTINE obj_SetIndx(obj, indx)
    CLASS(GmshPoint_), INTENT(INOUT) :: obj
    !! the gmsh point
    INTEGER(I4B), INTENT(IN) :: indx
    !! new index
  END SUBROUTINE obj_SetIndx
END INTERFACE

!----------------------------------------------------------------------------
!                                                               GetX@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get the x coordinate
!
! Returns the x coordinate of the point.
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/Initiate_test_1.F90)
!
! See also: [[obj_SetX]]

INTERFACE
  MODULE FUNCTION obj_GetX(obj) RESULT(ans)
    CLASS(GmshPoint_), INTENT(IN) :: obj
    !! the gmsh point
    REAL(DFP) :: ans
    !! the x coordinate
  END FUNCTION obj_GetX
END INTERFACE

!----------------------------------------------------------------------------
!                                                               GetY@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get the y coordinate
!
! Returns the y coordinate of the point.
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/Initiate_test_1.F90)
!
! See also: [[obj_SetY]]

INTERFACE
  MODULE FUNCTION obj_GetY(obj) RESULT(ans)
    CLASS(GmshPoint_), INTENT(IN) :: obj
    !! the gmsh point
    REAL(DFP) :: ans
    !! the y coordinate
  END FUNCTION obj_GetY
END INTERFACE

!----------------------------------------------------------------------------
!                                                               GetZ@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get the z coordinate
!
! Returns the z coordinate of the point.
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/Initiate_test_1.F90)
!
! See also: [[obj_SetZ]]

INTERFACE
  MODULE FUNCTION obj_GetZ(obj) RESULT(ans)
    CLASS(GmshPoint_), INTENT(IN) :: obj
    !! the gmsh point
    REAL(DFP) :: ans
    !! the z coordinate
  END FUNCTION obj_GetZ
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetMeshSize@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get the mesh size
!
! Returns the target element size near the point.
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/Initiate_test_1.F90)
!
! See also: [[obj_SetMeshSize]]

INTERFACE
  MODULE FUNCTION obj_GetMeshSize(obj) RESULT(ans)
    CLASS(GmshPoint_), INTENT(IN) :: obj
    !! the gmsh point
    REAL(DFP) :: ans
    !! the mesh size
  END FUNCTION obj_GetMeshSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetIndx@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get the index
!
! Returns the index (tag) of the point. The tag can be passed to a Gmsh
! function that takes a tag.
!
! Changes:
!   - 2026-12-22: returns INTEGER(I4B). Before, it returned REAL(DFP),
!     which an integer tag argument does not accept (#962).
!
! Returns:
!   ans : INTEGER(I4B) - index (tag) of the point
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/Initiate_test_1.F90)
! - [test 2](|classes|GmshPoint/examples/GetIndx_test_1.F90)
!
! See also: [[obj_SetIndx]]

INTERFACE
  MODULE FUNCTION obj_GetIndx(obj) RESULT(ans)
    CLASS(GmshPoint_), INTENT(IN) :: obj
    !! the gmsh point
    INTEGER(I4B) :: ans
    !! the index
  END FUNCTION obj_GetIndx
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Display gmsh point
!
! Prints the point to the screen or to a file unit.
! The output starts with `msg`.
! It then lists `x`, `y`, `z`, `meshSize` and `indx`.
!
! Changes:
!   - 2026-12-22: `obj` is INTENT(IN). Before, it was INTENT(INOUT),
!     although the method only reads it (#964).
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(GmshPoint_), INTENT(IN) :: obj
    !! the gmsh point
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output file
    !! If absent, the output goes to the screen.
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml1@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Import a gmsh point from a toml table
!
! Reads the point from a toml table and initiates `obj` with it.
! The table can have the keys `x`, `y`, `z`, `meshSize` and `id`.
! The key `id` gives the index of the point.
! A missing key gets the value 0, which is also the default of the
! type. A missing `meshSize` adds no mesh size constraint, and a
! missing `id` lets Gmsh choose the tag.
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml2]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(GmshPoint_), INTENT(INOUT) :: obj
    !! the gmsh point
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the keys of the point
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml2@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Import a gmsh point from a toml file
!
! Reads the toml config from a file or an open text file.
! It then finds the table called `tomlName` and reads the point from it.
! The table keys are those of [[obj_ImportFromToml1]].
!
! Pass either `afile` or `filename` to give the source of the config.
! If `printToml` is true, the method prints the table to the screen
! before it reads the point.
!
! Changes:
!   - 2026-12-22: `printToml` prints the table. Before, the method
!     ignored it (#964).
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|GmshPoint/examples/ImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml)
    CLASS(GmshPoint_), INTENT(INOUT) :: obj
    !! the gmsh point
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table that holds the point
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the toml config
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    !! The method opens, reads and closes this file.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print the table to the screen.
    !! Default: false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml3@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Import an array of gmsh points from a toml table
!
! Reads the toml array called `tomlName` from `table`.
! Each item of the array describes one point.
! The keys of an item are those of [[obj_ImportFromToml1]].
!
! If `obj` is not allocated, the method allocates it with one entry for
! each item.
! If `obj` is already allocated, its size must equal the number of items.
! The method creates a point for each entry that has no point yet.
!
! If the array is not in `table`, an `obj` that is not allocated gets
! size 0, and an allocated `obj` does not change.
!
! Changes:
!   - 2026-12-20: a missing array leaves an allocated `obj` unchanged.
!     Before, `obj` was allocated again, a runtime error (#959).
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/GmshPointImportFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml4]], [[obj_ImportFromToml1]]

INTERFACE GmshPointImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml3(obj, table, tomlName)
    TYPE(GmshPointPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! array of point pointers
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the array
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml array
  END SUBROUTINE obj_ImportFromToml3
END INTERFACE GmshPointImportFromToml

!----------------------------------------------------------------------------
!                                                 ImportFromToml4@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-25
! summary: Import an array of gmsh points from a toml file
!
! Reads the toml config from a file or an open text file.
! It then reads the array called `tomlName` into `obj`.
! The rules for `obj` and the array are those of [[obj_ImportFromToml3]].
! If `printToml` is true and the array is in the config, the method
! prints each table of the array to the screen before it reads the
! points.
!
! Changes:
!   - 2026-12-22: `printToml` prints the array. Before, the method
!     ignored it (#964).
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/GmshPointImportFromToml_test_1.F90)
! - [test 2](|classes|GmshPoint/examples/GmshPointImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml3]]

INTERFACE GmshPointImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml4(obj, tomlName, afile, filename, &
                                        printToml)
    TYPE(GmshPointPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! array of point pointers
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml array
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the toml config
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    !! The method opens, reads and closes this file.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print each table of the array to the screen.
    !! Default: false
  END SUBROUTINE obj_ImportFromToml4
END INTERFACE GmshPointImportFromToml

!----------------------------------------------------------------------------
!                                                 CreateGmshModel@GmshMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-26
! summary: Create the gmsh point in a gmsh model
!
! Adds the point to the geometry of the Gmsh model.
!
! If `indx` is not 0, the point uses `indx` as its tag.
! If `indx` is 0, Gmsh chooses the tag.
! The method then stores that tag in `indx`.
! If `meshSize` is 0, Gmsh adds no mesh size constraint at the point.
!
! Examples
!
! - [test 1](|classes|GmshPoint/examples/CreateGmshModel_test_1.F90)
! - [test 2](|classes|GmshPoint/examples/CreateGmshModel_test_2.F90)
!
! See also: [[obj_SetIndx]]

INTERFACE
  MODULE SUBROUTINE obj_CreateGmshModel(obj, gmsh)
    CLASS(GmshPoint_), INTENT(INOUT) :: obj
    !! the gmsh point
    TYPE(Gmsh_), INTENT(INOUT) :: gmsh
    !! the Gmsh session that owns the model
  END SUBROUTINE obj_CreateGmshModel
END INTERFACE

END MODULE GmshPoint_Class
