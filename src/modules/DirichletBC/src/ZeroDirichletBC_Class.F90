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
! date: 2026-12-03
! summary: Dirichlet boundary condition with value zero
!
! This module defines [[ZeroDirichletBC_]] and the routine
! `ZeroDirichletBCImportFromToml`, which imports a list of them.

MODULE ZeroDirichletBC_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE ConstDirichletBC_Class, ONLY: ConstDirichletBC_
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE

PUBLIC :: ZeroDirichletBC_
PUBLIC :: ZeroDirichletBCImportFromToml

!----------------------------------------------------------------------------
!                                                           ZeroDirichletBC_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Dirichlet boundary condition with value zero
!
! A Dirichlet boundary condition whose value is zero on its boundary.
! Its toml table has only `name`, `idof`, `isNormal`, `isTangent` and
! `boundary`. It has no `value` and no `nodalValueType`.
!
! After the import, it works like a constant `DirichletBC_` with value
! zero. Store it in a `DirichletBCPointer_` array. Then use the methods
! of the fields that take such arrays, for example `ApplyDirichletBC`
! and `GetDirichletBCIndex_`.
!
! Example of a toml table:
!
!```toml
! [[zeroDirichletBC]]
! name = "walls"
! idof = 1
! [zeroDirichletBC.boundary]
! isSelectionByMeshID = true
! [zeroDirichletBC.boundary.meshID]
! line = [1, 2]
!```
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/ZeroDirichletBCImportFromToml_test_1.F90)
!
! See also: [[ConstDirichletBC_]], [[DirichletBC_]]

TYPE, EXTENDS(ConstDirichletBC_) :: ZeroDirichletBC_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => &
    obj_ImportZeroBCFromToml
  !! Import a zero Dirichlet boundary condition from toml table
END TYPE ZeroDirichletBC_

!----------------------------------------------------------------------------
!                                                ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Import a zero Dirichlet boundary condition from toml table
!
! Reads one zero Dirichlet boundary condition from `table`.
! The value is set to zero.
!
! @note
! The debug build raises an error if `table` has the key `value`.
! @endnote
!
! See also: [[AbstractBC_:ImportZeroBCFromToml]]

INTERFACE
  MODULE SUBROUTINE obj_ImportZeroBCFromToml(obj, table, dom)
    CLASS(ZeroDirichletBC_), INTENT(INOUT) :: obj
    !! boundary condition
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of one boundary condition
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! domain
  END SUBROUTINE obj_ImportZeroBCFromToml
END INTERFACE

!----------------------------------------------------------------------------
!                                 ZeroDirichletBCImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Import a list of zero Dirichlet boundary conditions from toml
!
! Reads the array of tables named `tomlName` in `table`.
! Each entry becomes a [[ZeroDirichletBC_]] in `obj`.
!
! If `tomlName` is not found, there is nothing to import. Then `obj`
! gets the size 0 if it is not allocated. If it is allocated, it stays as
! it is.
! If `obj` is not allocated, it gets the size of the array.
!
! Use `DirichletBCDeallocate`, `DirichletBCDisplay` and
! `GetDirichletBCPointer` with the list.
!
! @note
! If `obj` is allocated, its size must equal the number of entries. An
! associated `obj(ii)%ptr` must point to a `ZeroDirichletBC_`.
! The debug build checks this.
! @endnote
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/ZeroDirichletBCImportFromToml_test_1.F90)
! - [test 2](|classes|DirichletBC/examples/DirichletBCImportFromToml_test_2.F90)

INTERFACE ZeroDirichletBCImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, dom, tomlName)
    TYPE(DirichletBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! list of boundary conditions, allocated if needed
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the array `tomlName`
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! domain
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the array of tables
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE ZeroDirichletBCImportFromToml

!----------------------------------------------------------------------------
!                                 ZeroDirichletBCImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Import a list of zero Dirichlet boundary conditions from a file
!
! Reads the toml file and calls the version of
! `ZeroDirichletBCImportFromToml` that takes a table.
! Give `afile` or `filename`.
! If `printToml` is true, it first prints the array `tomlName`.
!
! Changes:
!   - 2026-12-21: `printToml` works.
!
! Examples
!
! - [test 2](|classes|DirichletBC/examples/DirichletBCImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE ZeroDirichletBCImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, dom, tomlName, afile, filename, printToml)
    TYPE(DirichletBCPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! list of boundary conditions, allocated if needed
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! domain
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the array of tables
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print the array `tomlName`, default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE ZeroDirichletBCImportFromToml

END MODULE ZeroDirichletBC_Class
