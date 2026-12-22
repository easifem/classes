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

MODULE GmshCurveLoop_Class
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Gmsh_Class, ONLY: Gmsh_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE
PUBLIC :: GmshCurveLoop_
PUBLIC :: GmshCurveLoopPointer_
PUBLIC :: GmshCurveLoopImportFromToml

!----------------------------------------------------------------------------
!                                                             GmshCurveLoop_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Describes a closed loop of Gmsh curves
!
! `GmshCurveLoop_` holds the data of one curve loop of a Gmsh model.
! A curve loop is an ordered list of curve entities that form a closed
! boundary. A plane surface uses such a loop as its outer or inner
! boundary.
!
! The type has three components.
!
! - `indx` is the id of the loop in the Gmsh model. It defaults to 0,
!   so Gmsh picks the tag in `CreateGmshModel`, as for a loop read from
!   toml without `id`.
! - `reorient` tells whether the loop is reoriented. It defaults to
!   `.FALSE.`.
! - `curveId` holds the ids of the curve entities of the loop. It is
!   not allocated until the loop is set.
!
! All components are private. Use the type-bound procedures to read and
! change them.
!
! Changes:
!   - 2026-12-22: `indx` defaults to 0. Before, it was 1, so two new
!     loops both claimed tag 1 in Gmsh (#960).
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/CreateGmshModel_test_2.F90)
!
! See also: [[GmshCurveLoopPointer_]]

TYPE :: GmshCurveLoop_
  PRIVATE
  INTEGER(I4B) :: indx = math%zero_i
  !! id of the curve loop in the Gmsh model; the default 0 lets Gmsh
  !! pick the tag
  LOGICAL(LGT) :: reorient = math%no
  !! if `.TRUE.`, the loop is reoriented, default `.FALSE.`
  INTEGER(I4B), ALLOCATABLE :: curveId(:)
  !! ids of the curve entities that form the loop
CONTAINS

  ! @Methods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Sets `curveId`, `indx` and `reorient` in one call
  PROCEDURE, PUBLIC, PASS(obj) :: SetCurveId => obj_SetCurveId
  !! Sets the curve ids of the loop
  PROCEDURE, PUBLIC, PASS(obj) :: SetIndx => obj_SetIndx
  !! Sets the id of the loop
  PROCEDURE, PUBLIC, PASS(obj) :: SetReorient => obj_SetReorient
  !! Sets the reorient flag of the loop
  PROCEDURE, PUBLIC, PASS(obj) :: GetCurveId => obj_GetCurveId
  !! Returns the curve ids of the loop
  PROCEDURE, PUBLIC, PASS(obj) :: GetIndx => obj_GetIndx
  !! Returns the id of the loop
  PROCEDURE, PUBLIC, PASS(obj) :: GetReorient => obj_GetReorient
  !! Returns the reorient flag of the loop
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Prints the loop
  PROCEDURE, PUBLIC, PASS(obj) :: Copy => obj_Copy
  !! Copies another loop into this one

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Imports the loop from a toml table
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Imports the loop from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Generic name of the toml import methods

  !@GmshMethods
  PROCEDURE, PUBLIC, PASS(obj) :: CreateGmshModel => obj_CreateGmshModel
  !! Adds the loop to a Gmsh model
END TYPE GmshCurveLoop_

!----------------------------------------------------------------------------
!                                                      GmshCurveLoopPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper of GmshCurveLoop_
!
! `GmshCurveLoopPointer_` holds a pointer to a [[GmshCurveLoop_]].
! Use it to build arrays of pointers to curve loops.
!
! See also: [[GmshCurveLoop_]]

TYPE :: GmshCurveLoopPointer_
  CLASS(GmshCurveLoop_), POINTER :: ptr => NULL()
  !! pointer to a curve loop, not associated by default
END TYPE GmshCurveLoopPointer_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Initiate GmshCurveLoop
!
! Sets the curve ids, the id and the reorient flag of the loop.
! The routine copies `curveId` into `obj`. It replaces any curve ids
! stored before.
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/Initiate_test_1.F90)
!
! See also: [[GmshCurveLoop_:SetCurveId]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, curveId, indx, reorient)
    CLASS(GmshCurveLoop_), INTENT(INOUT) :: obj
    !! the curve loop
    INTEGER(I4B), INTENT(IN) :: curveId(:)
    !! ids of the curve entities that form the loop
    INTEGER(I4B), INTENT(IN) :: indx
    !! id of the loop
    LOGICAL(LGT), INTENT(IN) :: reorient
    !! if `.TRUE.`, the loop is reoriented
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetCurveId@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set CurveId in GmshCurveLoop
!
! Sets the curve ids of the loop.
! The routine copies `curveId` into `obj`. It replaces any curve ids
! stored before. The id and the reorient flag stay unchanged.
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/SetCurveId_test_1.F90)
!
! See also: [[GmshCurveLoop_:GetCurveId]]

INTERFACE
  MODULE SUBROUTINE obj_SetCurveId(obj, curveId)
    CLASS(GmshCurveLoop_), INTENT(INOUT) :: obj
    !! the curve loop
    INTEGER(I4B), INTENT(IN) :: curveId(:)
    !! ids of the curve entities that form the loop
  END SUBROUTINE obj_SetCurveId
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetIndx@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set indx GmshCurveLoop
!
! Sets the id of the loop in the Gmsh model.
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/SetCurveId_test_1.F90)
!
! See also: [[GmshCurveLoop_:GetIndx]]

INTERFACE
  MODULE SUBROUTINE obj_SetIndx(obj, indx)
    CLASS(GmshCurveLoop_), INTENT(INOUT) :: obj
    !! the curve loop
    INTEGER(I4B), INTENT(IN) :: indx
    !! id of the loop
  END SUBROUTINE obj_SetIndx
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetReorient@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set the reorient flag of a GmshCurveLoop
!
! Sets the reorient flag of the loop. The curve ids and the id of the
! loop do not change.
!
! Changes:
!   - 2026-12-22: bound to the type as `SetReorient`. Before, the type
!     had no binding, so the flag could not be set after `Initiate`
!     (#957).
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/SetReorient_test_1.F90)
!
! See also: [[GmshCurveLoop_:GetReorient]]

INTERFACE
  MODULE SUBROUTINE obj_SetReorient(obj, reorient)
    CLASS(GmshCurveLoop_), INTENT(INOUT) :: obj
    !! the curve loop
    LOGICAL(LGT), INTENT(IN) :: reorient
    !! if `.TRUE.`, the loop is reoriented
  END SUBROUTINE obj_SetReorient
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetCurveId@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get CurveId from GmshCurveLoop
!
! Returns a copy of the curve ids of the loop.
! The result is empty if no curve ids are set.
!
! Returns:
!   ans : INTEGER(I4B) - allocatable array of curve ids
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/Initiate_test_1.F90)
! - [test 1](|classes|GmshCurveLoop/examples/SetCurveId_test_1.F90)
! - [test 1](|classes|GmshCurveLoop/examples/Copy_test_1.F90)
!
! See also: [[GmshCurveLoop_:SetCurveId]]

INTERFACE
  MODULE FUNCTION obj_GetCurveId(obj) RESULT(ans)
    CLASS(GmshCurveLoop_), INTENT(IN) :: obj
    !! the curve loop
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! ids of the curve entities that form the loop
  END FUNCTION obj_GetCurveId
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetIndx@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get indx from GmshCurveLoop
!
! Returns the id of the loop in the Gmsh model.
!
! Returns:
!   ans : INTEGER(I4B) - id of the loop
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/Initiate_test_1.F90)
! - [test 1](|classes|GmshCurveLoop/examples/SetCurveId_test_1.F90)
! - [test 1](|classes|GmshCurveLoop/examples/Copy_test_1.F90)
!
! See also: [[GmshCurveLoop_:SetIndx]]

INTERFACE
  MODULE FUNCTION obj_GetIndx(obj) RESULT(ans)
    CLASS(GmshCurveLoop_), INTENT(IN) :: obj
    !! the curve loop
    INTEGER(I4B) :: ans
    !! id of the loop
  END FUNCTION obj_GetIndx
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetReorient@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get the reorient flag of a GmshCurveLoop
!
! Returns the reorient flag of the loop. A new loop has the flag
! `.FALSE.`.
!
! Changes:
!   - 2026-12-22: bound to the type as `GetReorient`. Before, the type
!     had no binding, so the flag could not be read (#957).
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if the loop is reoriented
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/SetReorient_test_1.F90)
!
! See also: [[GmshCurveLoop_:SetReorient]]

INTERFACE
  MODULE FUNCTION obj_GetReorient(obj) RESULT(ans)
    CLASS(GmshCurveLoop_), INTENT(IN) :: obj
    !! the curve loop
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the loop is reoriented
  END FUNCTION obj_GetReorient
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Copy@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-25
! summary: Copy GmshCurveLoop
!
! Copies the id, the reorient flag and the curve ids of `obj2` into
! `obj`. The routine replaces any curve ids stored in `obj`.
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/Copy_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(GmshCurveLoop_), INTENT(INOUT) :: obj
    !! the loop that receives the data
    CLASS(GmshCurveLoop_), INTENT(IN) :: obj2
    !! the loop to copy from
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Display GmshCurveLoop
!
! Prints the message `msg`, then the id and the reorient flag of the
! loop, whether the curve ids are allocated, and the curve ids if they
! are.
!
! Changes:
!   - 2026-12-22: prints whether the curve ids are allocated. Before, a
!     loop without curve ids passed an unallocated array to `Display`
!     (#958).
!   - 2026-12-22: `obj` is INTENT(IN). Before, it was INTENT(INOUT),
!     although the method only reads it (#961).
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/Display_test_1.F90)
! - [test 2](|classes|GmshCurveLoop/examples/Display_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(GmshCurveLoop_), INTENT(IN) :: obj
    !! the curve loop
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output; default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Import from toml table.
!
! Sets the curve loop from a toml table. The table has these keys.
!
! - `line` or `curve` is the array of curve ids. The routine reads
!   `line` first and reads `curve` only if `line` is missing.
! - `id` is the id of the loop. It defaults to 0, so that Gmsh picks
!   the id when the loop is created.
! - `reorient` is a boolean. It defaults to `.FALSE.`.
!
! @note
! The curve ids are required. In a debug build, the routine reports an
! error if both `line` and `curve` are missing.
! @endnote
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/ImportFromToml_test_1.F90)
!   reads through [[GmshCurveLoop_:ImportFromToml2]]
!
! See also: [[GmshCurveLoop_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(GmshCurveLoop_), INTENT(INOUT) :: obj
    !! the curve loop
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of one curve loop
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Import GmshCurveLoop from toml file
!
! Reads a toml file and imports the table named `tomlName` into `obj`.
! The file comes from `afile` if given, else from `filename`.
! The table has the same keys as in
! [[GmshCurveLoop_:ImportFromToml1]].
! If `printToml` is true, the routine prints the table to the screen
! before it reads the loop.
!
! Changes:
!   - 2026-12-22: `printToml` prints the table. Before, the routine
!     ignored it (#961).
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|GmshCurveLoop/examples/ImportFromToml_test_2.F90)
!
! See also: [[GmshCurveLoop_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(GmshCurveLoop_), INTENT(INOUT) :: obj
    !! the curve loop
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the table in the toml file
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the toml config
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file; the routine opens, reads and closes it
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
! summary: Initiate a vector of GmshCurveLoop_ from the toml table
!
! Imports an array of tables named `tomlName` from `table`. Each table
! describes one curve loop, as in [[GmshCurveLoop_:ImportFromToml1]].
!
! 1. If `tomlName` is not in `table`, the routine allocates an `obj`
!    that is not allocated with size zero. An allocated `obj` does not
!    change.
! 2. If `obj` is not allocated, the routine allocates it with one
!    entry per table.
! 3. For each entry whose `ptr` is not associated, the routine
!    allocates a new `GmshCurveLoop_`.
! 4. The routine imports each table into the loop that `ptr` points to.
!
! @note
! If `obj` is allocated already, its size must equal the number of
! tables. The routine does not resize it.
! @endnote
!
! Changes:
!   - 2026-12-20: a missing array leaves an allocated `obj` unchanged.
!     Before, `obj` was allocated again, a runtime error (#959).
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/GmshCurveLoopImportFromToml_test_1.F90)
! - [test 2](|classes|GmshCurveLoop/examples/GmshCurveLoopImportFromToml_test_2.F90)
!
! See also: [[GmshCurveLoop_:ImportFromToml4]]

INTERFACE GmshCurveLoopImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml3(obj, table, tomlName)
    TYPE(GmshCurveLoopPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! the vector of curve loop pointers to fill
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the array `tomlName`
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the array of tables in `table`
  END SUBROUTINE obj_ImportFromToml3
END INTERFACE GmshCurveLoopImportFromToml

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-25
! summary: Import a vector of GmshCurveLoopPointer_ from toml file
!
! Reads a toml file, then imports the array of tables named `tomlName`
! into `obj`. See [[GmshCurveLoop_:ImportFromToml3]] for the rules.
!
! The file comes from `afile` if given, else from `filename`.
! `obj` need not be allocated.
! If `printToml` is true and the array is in the file, the routine
! prints each table of the array to the screen before it reads the
! loops.
!
! Changes:
!   - 2026-12-22: `printToml` prints the array. Before, the routine
!     ignored it (#964, #961).
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/GmshCurveLoopImportFromToml_test_1.F90)
! - [test 3](|classes|GmshCurveLoop/examples/GmshCurveLoopImportFromToml_test_3.F90)
!
! See also: [[GmshCurveLoop_:ImportFromToml3]]

INTERFACE GmshCurveLoopImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml4( &
    obj, tomlName, afile, filename, printToml)
    TYPE(GmshCurveLoopPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! the vector of curve loop pointers to fill
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the array of tables in the toml file
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the toml config
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file; the routine opens, reads and closes it
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print each table of the array to the screen.
    !! Default: false
  END SUBROUTINE obj_ImportFromToml4
END INTERFACE GmshCurveLoopImportFromToml

!----------------------------------------------------------------------------
!                                                 CreateGmshModel@GmshMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-26
! summary: Create gmsh model for GmshCurveLoop_
!
! Adds the curve loop to the current Gmsh model through `gmsh%model%geo`.
! The curves must exist in the model before the call.
!
! If `indx` is not zero, the loop gets `indx` as its tag.
! If `indx` is zero, Gmsh picks a new tag. The routine stores that tag
! in `obj`.
!
! If no curve ids are set, the routine does nothing.
!
! @note
! The routine does not synchronize the model. Call the `synchronize`
! method of `gmsh%model%geo` afterwards.
! @endnote
!
! Examples
!
! - [test 1](|classes|GmshCurveLoop/examples/CreateGmshModel_test_1.F90)
!   needs a build with `USE_GMSH_SDK`
! - [test 2](|classes|GmshCurveLoop/examples/CreateGmshModel_test_2.F90)
!   needs a build with `USE_GMSH_SDK`
!
! See also: [[GmshCurveLoop_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_CreateGmshModel(obj, gmsh)
    CLASS(GmshCurveLoop_), INTENT(INOUT) :: obj
    !! the curve loop, `indx` may change if it is zero
    TYPE(Gmsh_), INTENT(INOUT) :: gmsh
    !! an initialized Gmsh session with a current model
  END SUBROUTINE obj_CreateGmshModel
END INTERFACE

END MODULE GmshCurveLoop_Class
