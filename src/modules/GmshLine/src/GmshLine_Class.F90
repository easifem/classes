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

MODULE GmshLine_Class
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Gmsh_Class, ONLY: Gmsh_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE
PUBLIC :: GmshLine_
PUBLIC :: GmshLinePointer_
PUBLIC :: GmshLineImportFromToml

!----------------------------------------------------------------------------
!                                                                  GmshLine_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: A straight line of a Gmsh geometry
!
! `GmshLine_` describes one straight line between two points.
! It holds the tags of the two end points and the tag of the line.
! The method `CreateGmshModel` adds the line to a Gmsh model.
!
! A new line has the end points 0 (not set) and the tag 0, so Gmsh
! picks its tag in `CreateGmshModel`. Set the end points with
! `Initiate` or `SetPointId` before `CreateGmshModel`.
!
! Changes:
!   - 2026-12-22: the end points have the default 0 and the tag has the
!     default 0, as in the toml import. Before, the end points had no
!     default and the tag was 1, so two new lines both claimed tag 1 in
!     Gmsh (#967).
!
! Examples
!
! - [test 1](|classes|GmshLine/examples/Initiate_test_1.F90)
! - [test 2](|classes|GmshLine/examples/CreateGmshModel_test_2.F90)
!
! See also: [[GmshLine_:Initiate]], [[GmshLine_:CreateGmshModel]]

TYPE :: GmshLine_
  PRIVATE
  INTEGER(I4B) :: pointId(2) = math%zero_i
  !! tags of the start point and the end point of the line;
  !! the default 0 means not set
  INTEGER(I4B) :: indx = math%zero_i
  !! tag of the line; the default 0 lets Gmsh pick the tag

CONTAINS

  ! @Methods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Sets the end points and the tag of the line
  PROCEDURE, PUBLIC, PASS(obj) :: SetPointId => obj_SetPointId
  !! Sets the end points of the line
  PROCEDURE, PUBLIC, PASS(obj) :: SetIndx => obj_SetIndx
  !! Sets the tag of the line
  PROCEDURE, PUBLIC, PASS(obj) :: GetPointId => obj_GetPointId
  !! Returns the end points of the line
  PROCEDURE, PUBLIC, PASS(obj) :: GetIndx => obj_GetIndx
  !! Returns the tag of the line
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Prints the line

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Initiates the line from a toml table
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Initiates the line from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Initiates the line from toml data

  ! @GmshMethods
  PROCEDURE, PUBLIC, PASS(obj) :: CreateGmshModel => obj_CreateGmshModel
  !! Adds the line to a Gmsh model
END TYPE GmshLine_

!----------------------------------------------------------------------------
!                                                          GmshLinePointer_
!----------------------------------------------------------------------------

TYPE :: GmshLinePointer_
  CLASS(GmshLine_), POINTER :: ptr => NULL()
END TYPE GmshLinePointer_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Initiate a Gmsh line from its two end points and its tag
!
! Sets the end points and the tag of the line.
! A second call replaces both values.
!
! Examples
!
! - [test 1](|classes|GmshLine/examples/Initiate_test_1.F90)
!
! See also: [[GmshLine_:SetPointId]], [[GmshLine_:SetIndx]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, pointId, indx)
    CLASS(GmshLine_), INTENT(INOUT) :: obj
    !! the line
    INTEGER(I4B), INTENT(IN) :: pointId(2)
    !! tags of the start point and the end point of the line
    INTEGER(I4B), INTENT(IN) :: indx
    !! tag of the line; 0 lets Gmsh pick the tag
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetPointId@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set the end points of a Gmsh line
!
! Sets the tags of the start point and the end point of the line.
! The tag of the line does not change.
!
! Examples
!
! - [test 1](|classes|GmshLine/examples/SetPointId_test_1.F90)
!
! See also: [[GmshLine_:GetPointId]]

INTERFACE
  MODULE SUBROUTINE obj_SetPointId(obj, pointId)
    CLASS(GmshLine_), INTENT(INOUT) :: obj
    !! the line
    INTEGER(I4B), INTENT(IN) :: pointId(2)
    !! tags of the start point and the end point of the line
  END SUBROUTINE obj_SetPointId
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetIndx@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set the tag of a Gmsh line
!
! Sets the tag of the line.
! The end points do not change.
!
! Examples
!
! - [test 1](|classes|GmshLine/examples/SetIndx_test_1.F90)
!
! See also: [[GmshLine_:GetIndx]]

INTERFACE
  MODULE SUBROUTINE obj_SetIndx(obj, indx)
    CLASS(GmshLine_), INTENT(INOUT) :: obj
    !! the line
    INTEGER(I4B), INTENT(IN) :: indx
    !! tag of the line; 0 lets Gmsh pick the tag
  END SUBROUTINE obj_SetIndx
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetPointId@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get the end points of a Gmsh line
!
! Returns the tags of the start point and the end point of the line.
!
! Examples
!
! - [test 1](|classes|GmshLine/examples/Initiate_test_1.F90)
!
! See also: [[GmshLine_:SetPointId]]

INTERFACE
  MODULE FUNCTION obj_GetPointId(obj) RESULT(ans)
    CLASS(GmshLine_), INTENT(IN) :: obj
    !! the line
    INTEGER(I4B) :: ans(2)
    !! tags of the start point and the end point of the line
  END FUNCTION obj_GetPointId
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetIndx@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get the tag of a Gmsh line
!
! Returns the tag of the line.
! A line that was never initiated has the tag 0 (Gmsh picks the tag).
! The tag can be passed to a Gmsh function that takes tags.
!
! Changes:
!   - 2026-12-22: returns INTEGER(I4B). Before, it returned REAL(DFP),
!     which an integer tag argument does not accept (#966).
!
! Returns:
!   ans : INTEGER(I4B) - tag of the line
!
! Examples
!
! - [test 1](|classes|GmshLine/examples/Initiate_test_1.F90)
! - [test 2](|classes|GmshLine/examples/GetIndx_test_1.F90)
!
! See also: [[GmshLine_:SetIndx]]

INTERFACE
  MODULE FUNCTION obj_GetIndx(obj) RESULT(ans)
    CLASS(GmshLine_), INTENT(IN) :: obj
    !! the line
    INTEGER(I4B) :: ans
    !! tag of the line
  END FUNCTION obj_GetIndx
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Display a Gmsh line
!
! Prints the message `msg`, then the end points and the tag of the line.
!
! Changes:
!   - 2026-12-22: `obj` is INTENT(IN). Before, it was INTENT(INOUT),
!     although the method only reads it (#968).
!
! Examples
!
! - [test 1](|classes|GmshLine/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(GmshLine_), INTENT(IN) :: obj
    !! the line
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the values
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output file; the default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Initiate a Gmsh line from a toml table
!
! Reads the keys below from `table` and initiates the line.
!
! - `point` is an array of two integers, the tags of the end points.
!   The key must be present.
! - `id` is an integer, the tag of the line. The default is 0.
!
! If `point` does not hold two tags, a debug build reports an error.
! The line then gets the first two tags, and a missing tag is 0.
!
! Changes:
!   - 2026-12-22: a `point` with more than two tags no longer writes
!     past the two point tags of the line (#965).
!
! Examples
!
! - [test 1](|classes|GmshLine/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|GmshLine/examples/ImportFromToml_test_2.F90)
!
! See also: [[GmshLine_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(GmshLine_), INTENT(INOUT) :: obj
    !! the line
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the keys `point` and `id`
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Initiate a Gmsh line from a toml file
!
! Reads the toml table `tomlName` from a file and initiates the line
! from it.
! Pass the file as `afile` or give its name as `filename`.
! The table holds the keys `point` and `id`.
! If `printToml` is true, the method prints the table to the screen
! before it reads the line.
!
! Changes:
!   - 2026-12-22: `printToml` prints the table. Before, the method
!     ignored it (#968).
!
! Examples
!
! - [test 1](|classes|GmshLine/examples/ImportFromToml_test_1.F90)
! - [test 3](|classes|GmshLine/examples/ImportFromToml_test_3.F90)
!
! See also: [[GmshLine_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(GmshLine_), INTENT(INOUT) :: obj
    !! the line
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table that describes the line
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the toml configuration
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file; the method opens and closes the file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print the table to the screen.
    !! Default: false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Import a vector of Gmsh lines from a toml table
!
! Reads the array of tables `tomlName` from `table`.
! Each element of the array describes one line, with the keys `point`
! and `id`.
! If the key is missing, an `obj` that is not allocated gets size 0,
! and an allocated `obj` does not change.
!
! If `obj` is not allocated, the routine allocates it with one element
! per table.
! A pointer in `obj` that is not associated gets a new `GmshLine_`.
!
! Changes:
!   - 2026-12-20: a missing array leaves an allocated `obj` unchanged.
!     Before, `obj` was allocated again, a runtime error (#959).
!
! Examples
!
! - [test 1](|classes|GmshLine/examples/GmshLineImportFromToml_test_1.F90)
!
! See also: [[GmshLine_:ImportFromToml1]]

INTERFACE GmshLineImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml3(obj, table, tomlName)
    TYPE(GmshLinePointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! the lines; the caller may allocate it first
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the array `tomlName`
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the array of tables
  END SUBROUTINE obj_ImportFromToml3
END INTERFACE GmshLineImportFromToml

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-25
! summary: Import a vector of Gmsh lines from a toml file
!
! Reads the array of tables `tomlName` from a file.
! Each element of the array describes one line.
! Pass the file as `afile` or give its name as `filename`.
! The rules for `obj` are the same as in [[GmshLine_:ImportFromToml3]].
! If `printToml` is true and the array is in the file, the method
! prints each table of the array to the screen before it reads the
! lines.
!
! Changes:
!   - 2026-12-22: `printToml` prints the array. Before, the method
!     ignored it (#964, #968).
!
! Examples
!
! - [test 1](|classes|GmshLine/examples/GmshLineImportFromToml_test_1.F90)
! - [test 2](|classes|GmshLine/examples/GmshLineImportFromToml_test_2.F90)
!
! See also: [[GmshLine_:ImportFromToml3]]

INTERFACE GmshLineImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml4( &
    obj, tomlName, afile, filename, printToml)
    TYPE(GmshLinePointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! the lines; the caller may allocate it first
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the array of tables
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the toml configuration
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file; the method opens and closes the file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print each table of the array to the screen.
    !! Default: false
  END SUBROUTINE obj_ImportFromToml4
END INTERFACE GmshLineImportFromToml

!----------------------------------------------------------------------------
!                                                CreateGmshModel@GmshMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-26
! summary: Add the line to the geometry of a Gmsh model
!
! Adds the line to the built-in geometry of `gmsh`.
! The line runs from the first to the second end point.
! The points must exist in the model already.
!
! If the tag of the line is not 0, the line gets this tag.
! If the tag is 0, Gmsh picks a tag, and `obj` stores it.
! A debug build reports an error if an end point tag is not positive.
!
! Changes:
!   - 2026-12-22: debug check that the end points are set (#967).
!
! Examples
!
! - [test 1](|classes|GmshLine/examples/CreateGmshModel_test_1.F90)
! - [test 2](|classes|GmshLine/examples/CreateGmshModel_test_2.F90)
!
! See also: [[GmshLine_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_CreateGmshModel(obj, gmsh)
    CLASS(GmshLine_), INTENT(INOUT) :: obj
    !! the line; a tag of 0 on input gets the tag from Gmsh
    TYPE(Gmsh_), INTENT(INOUT) :: gmsh
    !! the Gmsh instance that holds the model
  END SUBROUTINE obj_CreateGmshModel
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE GmshLine_Class
