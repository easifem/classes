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

MODULE AbstractStfemAlgorithm2_Class
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE

PUBLIC :: AbstractStfemAlgorithm2_

!----------------------------------------------------------------------------
!                                                    AbstractStfemAlgorithm2_
!----------------------------------------------------------------------------

!> author: Vikas Sharma
! date: 2025-12-12
! summary: Base type of displacement based time discontinuous Galerkin
!  algorithms.
!
! This type stores the coefficients of a space-time finite element
! algorithm. The stiffness matrix coefficient `stiffMatCoeff` is not the
! identity matrix.
!
! Let `Un`, `Vn` and `An` be the displacement, velocity and acceleration
! at time `tn`. Let `sol(1)`, `sol(2)`, ... be the solution dofs at the
! time nodes `t1`, `t2`, ... The coefficient vectors have `nnt + 3`
! entries. The first three entries multiply `Un`, `Vn` and `An`. The
! rest multiply the solution dofs.
!
! - `jumpDis` gives the jump of displacement:
!   `jumpDis(1)*Un + jumpDis(2)*Vn*dt + jumpDis(3)*An*dt^2` plus
!   `jumpDis(4)*sol(1) + ...`
! - `jumpVel` gives the jump of velocity in the same form.
! - `dis` gives the displacement update:
!   `dis(1)*Un + dis(2)*Vn*dt + dis(3)*An*dt^2 + dis(4)*sol(1)*dt + ...`
! - `vel` gives the velocity update:
!   `vel(1)*Un/dt + vel(2)*Vn + vel(3)*An*dt + vel(4)*sol(1) + ...`
! - `acc` gives the acceleration update:
!   `acc(1)*Un/dt^2 + acc(2)*Vn^2 + acc(3)*An + acc(4)*sol(1)/dt + ...`
!
! The matrix `mt` is `(T,dTdt)_In + TnxTn`. The matrix `kt` is
! `(T,T)_In`. The inverse of `kt` is `kt_inv`.
!
! Each real vector has a logical vector with the suffix `_zero`. It
! flags the entries that are approximately zero. Call
! [[AbstractStfemAlgorithm2_:MakeZeros]] to update the flags.
!
! [[AbstractStfemAlgorithm2_:AllocateData]] allocates the components.
!
! @note
! This type is a base type for the children `UStfemAlgorithm2_` and
! `VStfemAlgorithm2_`. It is not declared `ABSTRACT`, but its
! [[AbstractStfemAlgorithm2_:Initiate]] computes nothing. Use a child,
! for example from `StfemAlgorithm2Factory`. The children override
! `Initiate`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/AllocateData_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm2_:Initiate]]

TYPE :: AbstractStfemAlgorithm2_
  CHARACTER(1) :: scalingOpt = 'M'
  !! scaling option; the letters "I", "K" and "M" are expected
  LOGICAL(LGT) :: isInit = math%no
  !! `.TRUE.` if the object is initiated
  INTEGER(I4B) :: nrow = math%zero_i, ncol = math%zero_i
  !! number of rows and columns of the time matrices
  LOGICAL(LGT), ALLOCATABLE, DIMENSION(:) :: rhs_m_u1_zero, &
                                             rhs_k_u1_zero, &
                                             rhs_c_u1_zero, &
                                             rhs_m_v1_zero, &
                                             rhs_k_v1_zero, &
                                             rhs_c_v1_zero, &
                                             initialGuess_zero, &
                                             jumpDis_zero, &
                                             jumpVel_zero, &
                                             dis_zero, &
                                             vel_zero, &
                                             acc_zero
  !! flags for the vector with the same name without `_zero`;
  !! an entry is `.TRUE.` if the vector entry is approximately zero
  REAL(DFP), ALLOCATABLE, DIMENSION(:) :: rhs_m_u1, &
                                          rhs_k_u1, &
                                          rhs_c_u1, &
                                          rhs_m_v1, &
                                          rhs_k_v1, &
                                          rhs_c_v1, &
                                          initialGuess, &
                                          jumpDis, &
                                          jumpVel, &
                                          dis, &
                                          vel, &
                                          acc, &
                                          stvel_u0, &
                                          stdisp_u0
  !! coefficient vectors. `initialGuess`, `jumpDis`, `jumpVel`, `dis`,
  !! `vel` and `acc` have `nnt + 3` entries. The others have `nnt`
  !! entries. The `rhs_` vectors hold right-hand side coefficients.
  !! Their name gives the matrix (m, k, c) and the quantity (u1, v1).
  REAL(DFP), ALLOCATABLE, DIMENSION(:, :) :: massMatCoeff, &
                                             dampMatCoeff, &
                                             stiffMatCoeff, &
                                             forceCoeff, &
                                             stvel_sol, &
                                             stdisp_sol, &
                                             kt, &
                                             mt, &
                                             mt_inv, &
                                             kt_inv, &
                                             kt_inv_mt, &
                                             mt_inv_kt, &
                                             kt_mt_inv, &
                                             mt_kt_inv
  !! matrices with `nnt` rows and `nnt` columns. `massMatCoeff`,
  !! `dampMatCoeff`, `stiffMatCoeff` and `forceCoeff` multiply the mass,
  !! damping and stiffness matrices and the force vector. `kt` and `mt`
  !! are the time matrices. Names with `inv` hold inverses and products.
CONTAINS
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    IsInitiated => obj_IsInitiated
  !! Checks if the object is initiated
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiates the algorithm; a child overrides it, this one
  !! computes nothing
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    AllocateData => obj_AllocateData
  !! Allocates the data arrays
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    DEALLOCATE => obj_Deallocate
  !! Deallocates the data and resets the object
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    Display => obj_Display
  !! Displays the content of the object
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    MakeZeros => obj_MakeZeros
  !! Updates the zero flags from the coefficient vectors
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Imports the settings from a toml table
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: &
    ImportFromToml2 => obj_ImportFromToml2
  !! Imports the settings from a named table of a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Imports the settings from toml data
END TYPE AbstractStfemAlgorithm2_

!----------------------------------------------------------------------------
!                                                        IsInitiated@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-27
! summary: Checks if the object is initiated.
!
! This function returns the value of the `isInit` component.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/IsInitiated_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm2_:Initiate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(AbstractStfemAlgorithm2_), INTENT(IN) :: obj
    !! the algorithm object
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the object is initiated, `.FALSE.` otherwise
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                       AllocateData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Allocates the data arrays of the object for `nnt` time nodes.
!
! This routine allocates every vector and matrix component of `obj`.
! The vectors `initialGuess`, `jumpDis`, `jumpVel`, `dis`, `vel` and
! `acc` get `nnt + 3` entries.
! The other vectors get `nnt` entries.
! The matrices get `nnt` rows and `nnt` columns.
! Each zero flag gets the same size as the vector it describes.
!
! The routine does not fill the arrays with values. It does not set
! `isInit`.
!
! Changes:
!
!   - 2026-12-18: The component `kt_inv_tn` is removed. It was filled by
!     `UStfemAlgorithm2_` but never read.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/AllocateData_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm2_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_AllocateData(obj, nnt)
    CLASS(AbstractStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
    INTEGER(I4B), INTENT(IN) :: nnt
    !! number of time nodes, used to size the arrays
  END SUBROUTINE obj_AllocateData
END INTERFACE

!----------------------------------------------------------------------------
!                                                                Set@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Initiates the algorithm from element shape data.
!
! This routine is a placeholder that a child type must override. The
! base type does not know how to compute the coefficients, so this
! routine computes nothing. In a debug build it raises an error. In a
! release build it returns without a message.
!
! The children `UStfemAlgorithm2_` and `VStfemAlgorithm2_` override it.
! Their `Initiate` computes the coefficients from `elemsd` and
! `facetElemsd` and sets `obj%scalingOpt`.
!
! @warning
! Do not call this routine on an object whose dynamic type is
! `AbstractStfemAlgorithm2_`. It sets no component of `obj`, so
! `obj%IsInitiated()` stays false. Use a child type instead.
! @endwarning
!
! Changes:
!
!   - 2026-12-18: Documented as a routine that a child overrides. The
!     type stays non-abstract.
!
! See also: [[AbstractStfemAlgorithm2_:ImportFromToml]],
! [[UStfemAlgorithm2_:Initiate]], [[VStfemAlgorithm2_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, elemsd, facetElemsd, scalingOpt)
    CLASS(AbstractStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
    !! shape data of the element and of its facet
    CHARACTER(1), OPTIONAL, INTENT(IN) :: scalingOpt
    !! scaling option, not used by this routine
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                          MakeZeros@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Updates the zero flags from the coefficient vectors.
!
! For each coefficient vector, this routine sets the matching zero flag.
! An entry of the flag is `.TRUE.` when the entry of the vector is
! approximately zero. For example, `dis_zero` comes from `dis`.
! The routine covers `rhs_m_u1`, `rhs_k_u1`, `rhs_c_u1`, `rhs_m_v1`,
! `rhs_k_v1`, `rhs_c_v1`, `initialGuess`, `jumpDis`, `jumpVel`, `dis`,
! `vel` and `acc`.
!
! @note
! Call [[AbstractStfemAlgorithm2_:AllocateData]] first. The routine
! needs allocated vectors.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/MakeZeros_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm2_:AllocateData]]

INTERFACE
  MODULE SUBROUTINE obj_MakeZeros(obj)
    CLASS(AbstractStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
  END SUBROUTINE obj_MakeZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Displays the content of the object.
!
! This routine prints `msg` and the value of `isInit`.
! If the object is not initiated, it stops there.
!
! Otherwise it also prints `nrow` and `ncol`.
! Then it prints the coefficient vectors, the zero flags and the
! matrices `massMatCoeff`, `dampMatCoeff` and `stiffMatCoeff`.
! It uses `nrow` as the number of time nodes.
!
! Changes:
!
!   - 2026-12-18: `obj` is `INTENT(IN)`; before, it was `INTENT(INOUT)`
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(AbstractStfemAlgorithm2_), INTENT(IN) :: obj
    !! the algorithm object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number to print to
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Deallocates the data and resets the object.
!
! This routine resets `scalingOpt` to `"M"` and `isInit` to `.FALSE.`.
! It sets `nrow` and `ncol` to zero.
! It frees all vectors, matrices and zero flags. Calling it twice is
! safe.
!
! Changes:
!
!   - 2026-12-18: Also frees `stvel_u0`, `stdisp_u0`, `stvel_sol`,
!     `stdisp_sol`, `kt_mt_inv` and `mt_kt_inv`.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/Deallocate_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm2_:AllocateData]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Imports the algorithm settings from a toml table.
!
! This routine first calls [[AbstractStfemAlgorithm2_:Deallocate]].
! Then it reads the key `scalingOpt` from `table`.
! It stores the first letter of the value, in upper case, in
! `obj%scalingOpt`.
! The key is optional. Its default is `"M"`, the same as for a new
! object and after `Deallocate`.
! The expected letters are `"I"`, `"K"` and `"M"`. `Initiate` of the
! child types checks the letter. An empty value gives a blank, which is
! not a valid letter.
!
! The routine does not read the key `name`. It does not set `isInit`.
!
! This specific procedure is private. Call the generic `ImportFromToml`.
!
! Example of a toml table:
!
! ```toml
! [UStfemAlgorithm2]
! scalingOpt = "K"
! ```
!
! Changes:
!
!   - 2026-12-18: `scalingOpt` is optional with the default `"M"` in all
!     builds. Before, a debug build raised an error and a release build
!     used `"I"`. An empty value is safe.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/ImportFromToml_test_1.F90)
!
! - [test 2](|classes|AbstractStfemAlgorithm2/examples/ImportFromToml_test_2.F90)
!   missing and empty `scalingOpt`
!
! See also: [[AbstractStfemAlgorithm2_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(AbstractStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the key `scalingOpt`
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Imports the algorithm settings from a named toml table.
!
! This routine reads the toml data from `afile` or from `filename`.
! It finds the table called `tomlName`.
! Then it imports that table as in
! [[AbstractStfemAlgorithm2_:ImportFromToml1]].
!
! This specific procedure is private. Call the generic `ImportFromToml`.
!
! @note
! In a debug build, the routine raises an error if the table `tomlName`
! is not in the file.
! @endnote
!
! In a debug build, the routine also prints the table if `printToml` is
! true.
!
! Changes:
!
!   - 2026-12-18: `printToml` is used; before, it had no effect
!
! Examples
!
! - [test 2](|classes|AbstractStfemAlgorithm2/examples/ImportFromToml_test_2.F90)
! - [test 3](|classes|AbstractStfemAlgorithm2/examples/ImportFromToml_test_3.F90)
!   `printToml`
!
! See also: [[AbstractStfemAlgorithm2_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(AbstractStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table to read
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the toml data
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the table in debug mode; default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractStfemAlgorithm2_Class
