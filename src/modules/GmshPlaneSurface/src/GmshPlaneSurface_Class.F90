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

MODULE GmshPlaneSurface_Class
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Gmsh_Class, ONLY: Gmsh_
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE GmshCurveLoop_Class, ONLY: GmshCurveLoopPointer_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE
PUBLIC :: GmshPlaneSurface_
PUBLIC :: GmshPlaneSurfacePointer_
PUBLIC :: GmshPlaneSurfaceImportFromToml
INTEGER(I4B), PARAMETER :: innerloopExpandSize = math%two_i

!----------------------------------------------------------------------------
!                                                          GmshPlaneSurface_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-25
! summary: Gmsh plane surface
!
! A plane surface is the area inside an outer loop. Optional inner loops
! cut holes into it. Each loop is a [[GmshCurveLoop_]].
!
! The type stores the outer loop by value. It stores the inner loops as
! an array of pointers, `innerloops`. The first `innerloopsSize`
! entries of this array are in use; the others are spare capacity.
!
! The id `indx` is the tag of the surface in Gmsh. It defaults to 0,
! so Gmsh picks the tag in `CreateGmshModel`, as for a surface read
! from toml without `id`.
!
! Changes:
!   - 2026-12-22: `indx` defaults to 0. Before, it was 1 (#980).
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/Initiate_test_1.F90)
! - [test 2](|classes|GmshPlaneSurface/examples/Initiate_test_2.F90)
! - [test 3](|classes|GmshPlaneSurface/examples/CreateGmshModel_test_2.F90)

TYPE :: GmshPlaneSurface_
  PRIVATE
  INTEGER(I4B) :: indx = math%zero_i
  !! id of the surface; the default 0 lets Gmsh pick the tag
  INTEGER(I4B) :: innerloopsSize = math%zero_i
  !! number of inner loops in use
  INTEGER(I4B) :: innerloopsCapacity = math%zero_i
  !! number of inner loops that `innerloops` can hold
  TYPE(GmshCurveLoop_) :: outerloop
  !! outer boundary loop of the surface
  TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: innerloops(:)
  !! pointers to the loops of the holes inside the surface

CONTAINS

  !  @Methods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! set the surface from its loops and id
  PROCEDURE, PUBLIC, PASS(obj) :: SetOuterloop => obj_SetOuterloop
  !! set the outer loop
  PROCEDURE, PUBLIC, PASS(obj) :: SetInnerloops => obj_SetInnerloops
  !! replace all inner loops
  PROCEDURE, PUBLIC, PASS(obj) :: SetInnerloop => obj_SetInnerloop
  !! set one inner loop
  PROCEDURE, PUBLIC, PASS(obj) :: AddInnerloop => obj_AddInnerloop
  !! append an inner loop
  PROCEDURE, PUBLIC, PASS(obj) :: AllocateInnerloops => &
    obj_AllocateInnerloops
  !! make room for a given number of inner loops
  PROCEDURE, PUBLIC, PASS(obj) :: SetIndx => obj_SetIndx
  !! set the id of the surface
  PROCEDURE, PUBLIC, PASS(obj) :: GetOuterloop => obj_GetOuterloop
  !! get a copy of the outer loop
  PROCEDURE, PUBLIC, PASS(obj) :: GetInnerloops => &
    obj_GetInnerloops
  !! get pointers to all inner loops
  PROCEDURE, PUBLIC, PASS(obj) :: GetInnerloopPointer => &
    obj_GetInnerloopPointer
  !! get a pointer to one inner loop
  PROCEDURE, PUBLIC, PASS(obj) :: GetIndx => obj_GetIndx
  !! get the id of the surface
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! print the surface
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! free the inner loops and reset the surface
  FINAL :: obj_Final
  !! free the inner loops when the surface goes out of scope

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! read the surface from a toml table
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! read the surface from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! read the surface from toml

  ! @GmshMethods
  PROCEDURE, PUBLIC, PASS(obj) :: CreateGmshModel => obj_CreateGmshModel
  !! add the surface to a Gmsh model
END TYPE GmshPlaneSurface_

!----------------------------------------------------------------------------
!                                                   GmshPlaneSurfacePointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a GmshPlaneSurface_
!
! Wraps a pointer to [[GmshPlaneSurface_]]. Use it to build arrays of
! plane surfaces, for example with `GmshPlaneSurfaceImportFromToml`.

TYPE :: GmshPlaneSurfacePointer_
  CLASS(GmshPlaneSurface_), POINTER :: ptr => NULL()
  !! pointer to the plane surface
END TYPE GmshPlaneSurfacePointer_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Initiate GmshPlaneSurface
!
! Sets up a plane surface from its outer loop, its inner loops and its id.
!
! The routine copies `outerloop` and each loop of `innerloops` into `obj`.
! The routine skips an entry of `innerloops` with a null pointer.
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/Initiate_test_1.F90)
! - [test 2](|classes|GmshPlaneSurface/examples/Initiate_test_2.F90)
!
! See also: [[GmshPlaneSurface_:SetOuterloop]],
! [[GmshPlaneSurface_:SetInnerloops]], [[GmshPlaneSurface_:SetIndx]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, outerloop, innerloops, indx)
    CLASS(GmshPlaneSurface_), INTENT(INOUT) :: obj
    TYPE(GmshCurveLoop_), INTENT(IN) :: outerloop
    !! outer boundary loop of the surface
    TYPE(GmshCurveLoopPointer_), INTENT(IN) :: innerloops(:)
    !! loops of the holes inside the surface
    INTEGER(I4B), INTENT(IN) :: indx
    !! id of the surface
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetOuterloop@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set outerloop in GmshPlaneSurface
!
! Copies `outerloop` into the outer loop of the surface.
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/SetOuterloop_test_1.F90)
!
! See also: [[GmshPlaneSurface_:GetOuterloop]]

INTERFACE
  MODULE SUBROUTINE obj_SetOuterloop(obj, outerloop)
    CLASS(GmshPlaneSurface_), INTENT(INOUT) :: obj
    TYPE(GmshCurveLoop_), INTENT(IN) :: outerloop
    !! outer boundary loop of the surface
  END SUBROUTINE obj_SetOuterloop
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetInnerloops@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set all Innerloops in GmshPlaneSurface
!
! Replaces all inner loops of the surface with the loops in `innerloops`.
!
! The routine first resizes the inner loops to `SIZE(innerloops)`.
! It then copies each loop.
! The routine skips an entry with a null pointer.
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/SetInnerloops_test_1.F90)
!
! See also: [[GmshPlaneSurface_:SetInnerloop]],
! [[GmshPlaneSurface_:GetInnerloops]]

INTERFACE
  MODULE SUBROUTINE obj_SetInnerloops(obj, innerloops)
    CLASS(GmshPlaneSurface_), INTENT(INOUT) :: obj
    TYPE(GmshCurveLoopPointer_), INTENT(IN) :: innerloops(:)
    !! loops of the holes inside the surface
  END SUBROUTINE obj_SetInnerloops
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetInnerloop@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set an innerloop in GmshPlaneSurface
!
! Copies `innerloop` into the inner loop number `loopId`. If that
! entry has no loop yet, the method creates one.
!
! @note
! Space for the inner loops must exist before the call. Call
! `AllocateInnerloops` or `Initiate` first. `loopId` must not exceed
! the current number of inner loops.
! @endnote
!
! Changes:
!   - 2026-12-22: allocates the loop of the entry. Before, it allocated
!     the array of inner loops again, which stopped with "already
!     allocated" (#975).
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/SetInnerloop_test_1.F90)
!
! See also: [[GmshPlaneSurface_:AllocateInnerloops]],
! [[GmshPlaneSurface_:AddInnerloop]]

INTERFACE
  MODULE SUBROUTINE obj_SetInnerloop(obj, innerloop, loopId)
    CLASS(GmshPlaneSurface_), INTENT(INOUT) :: obj
    TYPE(GmshCurveLoop_), TARGET, INTENT(IN) :: innerloop
    !! loop to copy
    INTEGER(I4B), INTENT(IN) :: loopId
    !! position of the inner loop, in the range 1 to the number of loops
  END SUBROUTINE obj_SetInnerloop
END INTERFACE

!----------------------------------------------------------------------------
!                                                       AddInnerloop@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Append an inner loop to GmshPlaneSurface
!
! Appends a copy of `innerloop` after the existing inner loops.
! The number of inner loops grows by one. If the array of inner loops
! is full, or not allocated, it grows by two entries and keeps the
! loops it holds.
!
! Changes:
!   - 2026-12-22: works on a new surface. Before, it deallocated the
!     array of inner loops although it was not allocated. The array
!     grows by two entries, not one (#977).
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/AddInnerloop_test_1.F90)
!
! See also: [[GmshPlaneSurface_:SetInnerloop]]

INTERFACE
  MODULE SUBROUTINE obj_AddInnerloop(obj, innerloop)
    CLASS(GmshPlaneSurface_), INTENT(INOUT) :: obj
    TYPE(GmshCurveLoop_), TARGET, INTENT(IN) :: innerloop
    !! loop to append
  END SUBROUTINE obj_AddInnerloop
END INTERFACE

!----------------------------------------------------------------------------
!                                                  AllocateInnerloops@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: allocate inner loops
!
! Makes room for `tsize` inner loops and sets their number to `tsize`.
!
! If the current storage is large enough, the routine keeps it.
! Otherwise the routine grows the storage and keeps the loops it holds.
! New entries have no loop; set them with `SetInnerloop`.
!
! Changes:
!   - 2026-12-22: keeps the loops when the storage grows. Before, it
!     dropped the pointers, and the loops leaked (#979).
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/AllocateInnerloops_test_1.F90)
! - [test 2](|classes|GmshPlaneSurface/examples/Deallocate_test_1.F90)
!
! See also: [[GmshPlaneSurface_:SetInnerloop]]

INTERFACE
  MODULE SUBROUTINE obj_AllocateInnerloops(obj, tsize)
    CLASS(GmshPlaneSurface_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: tsize
    !! number of inner loops
  END SUBROUTINE obj_AllocateInnerloops
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-22
! summary: Free the inner loops and reset a GmshPlaneSurface
!
! The surface owns copies of its inner loops. Deallocate frees them and
! the array that holds them. It removes the curve ids of the outer loop,
! sets the number of inner loops to 0 and the id to 0 (Gmsh picks the
! tag).
!
! @note
! Pointers from `GetInnerloops` and `GetInnerloopPointer` point to the
! loops of the surface. They are not valid after Deallocate.
! @endnote
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/Deallocate_test_1.F90)
!
! See also: [[GmshPlaneSurface_:AllocateInnerloops]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(GmshPlaneSurface_), INTENT(INOUT) :: obj
    !! the plane surface
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Final@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-22
! summary: Finalizer of `GmshPlaneSurface_`
!
! The compiler calls this routine when a `GmshPlaneSurface_` object goes
! out of scope. It frees the inner loops with [[obj_Deallocate]].

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(GmshPlaneSurface_), INTENT(INOUT) :: obj
    !! the plane surface to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetIndx@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set the id of GmshPlaneSurface
!
! Sets the id of the surface to `indx`.
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/SetIndx_test_1.F90)
!
! See also: [[GmshPlaneSurface_:GetIndx]]

INTERFACE
  MODULE SUBROUTINE obj_SetIndx(obj, indx)
    CLASS(GmshPlaneSurface_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: indx
    !! id of the surface
  END SUBROUTINE obj_SetIndx
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetOuterloop@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get outerloop from GmshPlaneSurface
!
! Returns a copy of the outer loop of the surface.
!
! Returns:
!   ans : `GmshCurveLoop_` - copy of the outer loop
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/SetOuterloop_test_1.F90)
!
! See also: [[GmshPlaneSurface_:SetOuterloop]]

INTERFACE
  MODULE FUNCTION obj_GetOuterloop(obj) RESULT(ans)
    CLASS(GmshPlaneSurface_), INTENT(IN) :: obj
    TYPE(GmshCurveLoop_) :: ans
    !! copy of the outer loop
  END FUNCTION obj_GetOuterloop
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetInnerloops@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get all innerloops from GmshPlaneSurface
!
! Returns pointers to all inner loops of the surface.
!
! @note
! The pointers refer to the loops stored in `obj`. They are not copies.
! Changing a loop through `ans` changes the surface.
! @endnote
!
! Returns:
!   ans : `GmshCurveLoopPointer_` - one pointer per inner loop
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/SetInnerloops_test_1.F90)
! - [test 1](|classes|GmshPlaneSurface/examples/AllocateInnerloops_test_1.F90)
!
! See also: [[GmshPlaneSurface_:SetInnerloops]],
! [[GmshPlaneSurface_:GetInnerloopPointer]]

INTERFACE
  MODULE FUNCTION obj_GetInnerloops(obj) RESULT(ans)
    CLASS(GmshPlaneSurface_), INTENT(IN) :: obj
    TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: ans(:)
    !! pointers to the inner loops, one for each loop
  END FUNCTION obj_GetInnerloops
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetInnerloopPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get an innerloop from GmshPlaneSurface
!
! Returns a pointer to the inner loop number `loopId`.
!
! @note
! The pointer refers to the loop stored in `obj`. It is not a copy.
! @endnote
!
! Returns:
!   ans : `CLASS(GmshCurveLoop_), POINTER` - the inner loop
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/SetInnerloop_test_1.F90)
! - [test 2](|classes|GmshPlaneSurface/examples/Initiate_test_2.F90)
!
! See also: [[GmshPlaneSurface_:GetInnerloops]]

INTERFACE
  MODULE FUNCTION obj_GetInnerloopPointer(obj, loopId) RESULT(ans)
    CLASS(GmshPlaneSurface_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: loopId
    !! position of the inner loop, in the range 1 to the number of loops
    CLASS(GmshCurveLoop_), POINTER :: ans
    !! pointer to the inner loop
  END FUNCTION obj_GetInnerloopPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetIndx@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get indx from GmshPlaneSurface
!
! Returns the id (tag) of the surface. The tag can be passed to a Gmsh
! function that takes tags.
!
! Changes:
!   - 2026-12-22: returns INTEGER(I4B). Before, it returned REAL(DFP),
!     which an integer tag argument does not accept (#978).
!
! Returns:
!   ans : INTEGER(I4B) - id of the surface
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/SetIndx_test_1.F90)
! - [test 2](|classes|GmshPlaneSurface/examples/GetIndx_test_1.F90)
!
! See also: [[GmshPlaneSurface_:SetIndx]]

INTERFACE
  MODULE FUNCTION obj_GetIndx(obj) RESULT(ans)
    CLASS(GmshPlaneSurface_), INTENT(IN) :: obj
    !! the plane surface
    INTEGER(I4B) :: ans
    !! id of the surface
  END FUNCTION obj_GetIndx
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Display GmshPlaneSurface
!
! Prints the plane surface.
!
! The output holds the message `msg`, the id, the outer loop and the
! number and capacity of the inner loops. It then lists each inner loop.
! The routine skips null pointers.
!
! Changes:
!   - 2026-12-22: the number and capacity of the inner loops go to
!     `unitno`. Before, they went to the screen. `obj` is INTENT(IN)
!     (#981).
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/Display_test_1.F90)
! - [test 2](|classes|GmshPlaneSurface/examples/Display_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(GmshPlaneSurface_), INTENT(IN) :: obj
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output file
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Import from toml table.
!
! Sets the plane surface from a toml table.
!
! The table has these keys.
!
! - `outerloop`: a table with the outer loop. You must give it.
! - `innerloops`: an array of tables, one for each inner loop. It is
!   optional.
! - `id`: the id of the surface. The default is 0.
!
! Changes:
!   - 2026-12-22: frees the inner loops read from toml after it copies
!     them into the surface. Before, they leaked (#979).
!
! Examples
!
! - [test 2](|classes|GmshPlaneSurface/examples/ImportFromToml_test_2.F90)
!
! See also: [[GmshPlaneSurface_:ImportFromToml2]],
! [[GmshPlaneSurface_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(GmshPlaneSurface_), INTENT(INOUT) :: obj
    !! plane surface to set
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the surface
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Import GmshPlaneSurface from toml file
!
! Reads the plane surface from the table `tomlName` of a toml file.
!
! The toml source is either the open file `afile` or the file named
! `filename`. Give one of them. The routine then reads the table in the
! same way as the version that takes a toml table.
! If `printToml` is true, the routine prints the table to the screen
! before it reads the surface.
!
! Changes:
!   - 2026-12-22: `printToml` prints the table. Before, the routine
!     ignored it (#981).
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/ImportFromToml_test_1.F90)
! - [test 3](|classes|GmshPlaneSurface/examples/ImportFromToml_test_3.F90)
!
! See also: [[GmshPlaneSurface_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(GmshPlaneSurface_), INTENT(INOUT) :: obj
    !! plane surface to set
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table that holds the surface
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! open text file that holds the toml config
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
! summary: Initiate a vector of GmshPlaneSurface_ from the toml table
!
! Reads the array of tables `tomlName` from `table` and creates one
! plane surface for each entry.
!
! If the array is not in `table`, an `obj` that is not allocated gets
! size zero, and an allocated `obj` does not change.
!
! @note
! If `obj` is already allocated, its size must equal the number of
! entries in the array. The routine then reuses the pointers that are
! already associated.
! @endnote
!
! Changes:
!   - 2026-12-20: a missing array leaves an allocated `obj` unchanged.
!     Before, `obj` was allocated again, a runtime error (#959).
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/GmshPlaneSurfaceImportFromToml_test_1.F90)
!
! See also: [[GmshPlaneSurface_:ImportFromToml]]

INTERFACE GmshPlaneSurfaceImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml3(obj, table, tomlName)
    TYPE(GmshPlaneSurfacePointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! plane surfaces read from the table, one for each entry
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the array
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml array of tables
  END SUBROUTINE obj_ImportFromToml3
END INTERFACE GmshPlaneSurfaceImportFromToml

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-25
! summary: Import a vector of GmshPlaneSurfacePointer_ from toml file
!
! Reads the array of tables `tomlName` from a toml file and creates one
! plane surface for each table.
!
! The toml source is either the open file `afile` or the file named
! `filename`. Give one of them. The routine then calls the version of
! `GmshPlaneSurfaceImportFromToml` that takes a toml table.
! If `printToml` is true and the array is in the file, the routine
! prints each table of the array to the screen before it reads the
! surfaces.
!
! Changes:
!   - 2026-12-22: `printToml` prints the array. Before, the routine
!     ignored it (#964, #981).
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/GmshPlaneSurfaceImportFromToml_test_1.F90)
! - [test 2](|classes|GmshPlaneSurface/examples/GmshPlaneSurfaceImportFromToml_test_2.F90)
!
! See also: [[GmshPlaneSurface_:ImportFromToml]]

INTERFACE GmshPlaneSurfaceImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml4( &
    obj, tomlName, afile, filename, printToml)
    TYPE(GmshPlaneSurfacePointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! plane surfaces read from the file, one for each toml table
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml array of tables
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! open text file that holds the toml config
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file; the routine opens, reads and closes it
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print each table of the array to the screen.
    !! Default: false
  END SUBROUTINE obj_ImportFromToml4
END INTERFACE GmshPlaneSurfaceImportFromToml

!----------------------------------------------------------------------------
!                                                 CreateGmshModel@GmshMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-26
! summary: Create gmsh model for plane surface
!
! Adds the plane surface to the geometry of `gmsh`.
!
! The routine does the following steps.
!
! 1. It adds the outer loop to the model.
! 2. It adds each inner loop to the model. It skips null pointers.
! 3. It adds the surface, bounded by the outer loop and the inner loops
!    that exist.
!
! If the id of the surface is not zero, it becomes the Gmsh tag of the
! surface. If the id is zero, Gmsh picks a tag. The routine then stores
! that tag as the new id of the surface.
!
! Changes:
!   - 2026-12-22: an inner loop entry without a loop is skipped. Before,
!     its tag 0 went to Gmsh (#980).
!
! Examples
!
! - [test 1](|classes|GmshPlaneSurface/examples/CreateGmshModel_test_1.F90)
! - [test 2](|classes|GmshPlaneSurface/examples/CreateGmshModel_test_2.F90)
!
! See also: [[GmshPlaneSurface_:GetIndx]]

INTERFACE
  MODULE SUBROUTINE obj_CreateGmshModel(obj, gmsh)
    CLASS(GmshPlaneSurface_), INTENT(INOUT) :: obj
    !! plane surface; its id may change if it is zero on entry
    TYPE(Gmsh_), INTENT(INOUT) :: gmsh
    !! Gmsh object that receives the geometry
  END SUBROUTINE obj_CreateGmshModel
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE GmshPlaneSurface_Class
