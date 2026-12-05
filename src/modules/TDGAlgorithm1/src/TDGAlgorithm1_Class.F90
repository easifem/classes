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

MODULE TDGAlgorithm1_Class
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE

PUBLIC :: TDGAlgorithm1_

CHARACTER(*), PARAMETER :: modName = "TDGAlgorithm1_Class()"

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-24
! summary: Coefficients of the time discontinuous Galerkin method for a
!   first order system
!
! `TDGAlgorithm1_` holds the coefficients of the time discontinuous
! Galerkin method for `M du/dt + K u = F`. Here `M` and `K` are space
! matrices, for example the mass and diffusion matrices. The method
! works on one time slab `(tn, tn+1]` at a time.
!
! In the slab, `u` is a sum of time shape functions `T_i` times nodal
! values `sol(i)`. The slab has `nrow` time shape functions. The
! solution may jump at `tn`. Its value `u0` from the previous slab
! enters through the right hand side.
!
! The kernel uses the coefficients in this way.
!
! 1. The block `(a, b)` of the space-time matrix is
!    `mt(a, b) M + kt(a, b) K`.
! 2. The block `a` of the right hand side gets `rhs_m_u1(a) M u0`.
!    It also gets `rhs_m_v1(a) dt M v0`, `rhs_k_u1(a) dt K u0` and
!    `rhs_k_v1(a) dt^2 K v0`. Here `v0` is the rate `du/dt` at `tn`.
! 3. The new value is
!    `u(tn+1) = dis(1) u0 + dis(2) dt v0 + SUM(dis(i+2) sol(i))`.
!    The new rate uses `vel` in the same way.
!
! `Initiate` computes the coefficients from the shape data of the time
! element:
!
! - `mt(i, j)` is the integral of `T_i dT_j/dt` plus
!   `T_i(tn+) T_j(tn+)`.
! - `kt(i, j)` is the integral of `T_i T_j`. It contains the time step
!   size.
! - `rhs_m_u1(i) = T_i(tn+)`.
! - `dis(i+2) = T_i(tn+1)` and `vel(i+2) = dT_i/dt(tn+1)`.
!
! All other coefficients are zero. Each coefficient array has a flag
! array `*_zero`, which is true where the coefficient is zero. A kernel
! can skip those terms.
!
! `Initiate` allocates the arrays. Their size depends on `nrow`.

TYPE :: TDGAlgorithm1_
  LOGICAL(LGT) :: isInit = .FALSE.
  !! Flag to check if the object is initiated

  CHARACTER(4) :: name = "TDG1"
  !! name of the method, "TDG1" before Initiate and "TDG " after it

  INTEGER(I4B) :: nrow = 0_I4B, ncol = 0_I4B
  !! number of time shape functions, rows and columns of mt and kt

  REAL(DFP), ALLOCATABLE :: initialGuess(:)
  !! coefficient for initial guess of solution, size nrow + 2
  LOGICAL(LGT), ALLOCATABLE :: initialGuess_zero(:)
  !! true where `initialGuess` is zero

  REAL(DFP), ALLOCATABLE :: dis(:)
  !! coefficients for the update of u, size nrow + 2
  !! u(tn+1) = dis(1)*u0 + dis(2)*v0*dt + SUM(dis(i+2)*sol(i))
  !! dis(1) coefficient of u at tn
  !! dis(2) coefficient of the rate v at tn
  !! dis(3:nrow+2) coefficients of the time nodal values sol
  LOGICAL(LGT), ALLOCATABLE :: dis_zero(:)
  !! true where `dis` is zero

  REAL(DFP), ALLOCATABLE :: vel(:)
  !! coefficients for the update of the rate v, size nrow + 2
  !! v(tn+1) = vel(1)*u0/dt + vel(2)*v0 + SUM(vel(i+2)*sol(i))
  !! vel(1) coefficient of u at tn
  !! vel(2) coefficient of the rate v at tn
  !! vel(3:nrow+2) `dT_i/dt` at tn+1, it contains 1/dt
  LOGICAL(LGT), ALLOCATABLE :: vel_zero(:)
  !! true where `vel` is zero

  REAL(DFP), ALLOCATABLE :: mt(:, :)
  !! coefficient for mass matrix in space (Ms), size (nrow, ncol)

  REAL(DFP), ALLOCATABLE :: kt(:, :)
  !! coefficient for stiffness matrix in space (Ks*dt), size (nrow, ncol)

  REAL(DFP), ALLOCATABLE :: rhs_m_u1(:)
  !! coefficient of Ms*Un in the right hand side, size nrow
  REAL(DFP), ALLOCATABLE :: rhs_m_v1(:)
  !! coefficient of Ms*Vn*dt in the right hand side, size nrow
  REAL(DFP), ALLOCATABLE :: rhs_k_u1(:)
  !! coefficient of Ks*Un*dt in the right hand side, size nrow
  REAL(DFP), ALLOCATABLE :: rhs_k_v1(:)
  !! coefficient of Ks*Vn*dt^2 in the right hand side, size nrow

  LOGICAL(LGT), ALLOCATABLE :: rhs_m_u1_zero(:)
  !! true where `rhs_m_u1` is zero
  LOGICAL(LGT), ALLOCATABLE :: rhs_m_v1_zero(:)
  !! true where `rhs_m_v1` is zero
  LOGICAL(LGT), ALLOCATABLE :: rhs_k_u1_zero(:)
  !! true where `rhs_k_u1` is zero
  LOGICAL(LGT), ALLOCATABLE :: rhs_k_v1_zero(:)
  !! true where `rhs_k_v1` is zero

CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! Returns true if the coefficients are computed
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Compute the coefficients from the time shape data
  PROCEDURE, PRIVATE, PASS(obj) :: AllocateData => obj_AllocateData
  !! Allocate the coefficient arrays for nrow time nodes
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Free the arrays and reset the object
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content
  PROCEDURE, PUBLIC, PASS(obj) :: MakeZeros => obj_MakeZeros
  !! Set the zero flags from the coefficients
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import from a toml table
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Import from toml
END TYPE TDGAlgorithm1_

!----------------------------------------------------------------------------
!                                              IsInitiated@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-27
! summary: Returns true if the coefficients are computed
!
! Returns:
!   ans : LOGICAL(LGT) - true after Initiate, false after Deallocate or
!   ImportFromToml
!
! Examples
!
!```fortran
! PROGRAM main
! USE BaseType, ONLY: ElemShapeData_
! USE TDGAlgorithm1_Class, ONLY: TDGAlgorithm1_
! USE Test_Method, ONLY: OK
! IMPLICIT NONE
!
! TYPE(TDGAlgorithm1_) :: obj
! TYPE(ElemShapeData_) :: elemsd, facetElemsd
!
! ! elemsd, facetElemsd: shape data of the time element and its facets,
! ! see the test for a helper that builds them
!
! CALL OK(.NOT. obj%IsInitiated(), "not initiated")
! CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
! CALL OK(obj%IsInitiated(), "initiated")
!
! END PROGRAM main
!```
!
! - [test 1](|classes|TDGAlgorithm1/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(TDGAlgorithm1_), INTENT(IN) :: obj
    !! time integration object
    LOGICAL(LGT) :: ans
    !! true if initiated
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Compute the coefficients from the time shape data
!
! The routine computes all coefficients of one time slab, see
! [[TDGAlgorithm1_]]. It first resets the object. Then it sets `nrow`
! and `ncol` to the number of time shape functions and allocates the
! arrays. It also sets the zero flags and marks the object as
! initiated.
!
! `elemsd` is the shape data of the time element in global time. It
! gives `mt` and `kt`. `facetElemsd` is the shape data at the two ends
! of the slab. Its first point is `tn` and its second point is `tn+1`.
! It gives the jump term of `mt`, `rhs_m_u1`, `dis` and `vel`.
!
! For a linear element with `h = tn+1 - tn` it gives
!
! - `kt = h/6 [2, 1; 1, 2]` and `mt = [1/2, 1/2; -1/2, 1/2]`;
! - `rhs_m_u1 = [1, 0]`;
! - `dis = [0, 0, 0, 1]` and `vel = [0, 0, -1/h, 1/h]`.
!
! Call it again when the time step size or the time element changes.
!
! Changes:
!   - 2026-12-05: Allocates the arrays for `nrow` time shape functions.
!     The order has no maximum.
!
! Examples
!
!```fortran
! PROGRAM main
! USE BaseType, ONLY: ElemShapeData_
! USE TDGAlgorithm1_Class, ONLY: TDGAlgorithm1_
! USE Test_Method, ONLY: OK
! IMPLICIT NONE
!
! TYPE(TDGAlgorithm1_) :: obj
! TYPE(ElemShapeData_) :: elemsd, facetElemsd
!
! ! elemsd, facetElemsd: shape data of the time element and its facets,
! ! see the test for a helper that builds them
!
! CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
! CALL OK(obj%nrow .EQ. elemsd%nns, "nrow")
! CALL OK(SIZE(obj%dis) .EQ. obj%nrow + 2, "size of dis")
!
! END PROGRAM main
!```
!
! - [test 1](|classes|TDGAlgorithm1/examples/Initiate_test_1.F90)
!
! See also: [[obj_IsInitiated]], [[obj_MakeZeros]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, elemsd, facetElemsd)
    CLASS(TDGAlgorithm1_), INTENT(INOUT) :: obj
    !! time integration object
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
    !! `elemsd`: shape data of the time element in global time
    !! `facetElemsd`: shape data at tn (point 1) and tn+1 (point 2)
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                             AllocateData@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Allocate the coefficient arrays
!
! The routine allocates the coefficient arrays for `nnt` time shape
! functions and sets them to zero. `Initiate` calls it.
!
! - `initialGuess`, `dis`, `vel` and their flags get `nnt + 2` entries.
! - `rhs_m_u1`, `rhs_m_v1`, `rhs_k_u1`, `rhs_k_v1` and their flags get
!   `nnt` entries.
! - `mt` and `kt` get `nnt` rows and `nnt` columns.
!
! It does not set `nrow` and `ncol`.

INTERFACE
  MODULE SUBROUTINE obj_AllocateData(obj, nnt)
    CLASS(TDGAlgorithm1_), INTENT(INOUT) :: obj
    !! time integration object
    INTEGER(I4B), INTENT(IN) :: nnt
    !! number of time nodes (shape functions in time)
  END SUBROUTINE obj_AllocateData
END INTERFACE

!----------------------------------------------------------------------------
!                                                MakeZeros@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Set the zero flags from the coefficients
!
! The routine sets each `*_zero` flag to true where the matching
! coefficient is zero. A kernel can skip the terms with a zero
! coefficient. `Initiate` calls it.
!
! @note
! The coefficient arrays must be allocated, so call it only after
! `Initiate`.
! @endnote
!
! Examples
!
! - [test 1](|classes|TDGAlgorithm1/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_MakeZeros(obj)
    CLASS(TDGAlgorithm1_), INTENT(INOUT) :: obj
    !! time integration object, initiated
  END SUBROUTINE obj_MakeZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Display the content
!
! The routine displays `msg` and `isInit`. If the object is initiated,
! it also displays the name, `nrow`, `ncol`, the coefficients and their
! zero flags.
!
! Examples
!
!```fortran
! PROGRAM main
! USE BaseType, ONLY: ElemShapeData_
! USE TDGAlgorithm1_Class, ONLY: TDGAlgorithm1_
! USE Test_Method, ONLY: OK
! IMPLICIT NONE
!
! TYPE(TDGAlgorithm1_) :: obj
! TYPE(ElemShapeData_) :: elemsd, facetElemsd
!
! ! elemsd, facetElemsd: shape data of the time element and its facets,
! ! see the test for a helper that builds them
!
! CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
! CALL obj%Display("TDGAlgorithm1")
!
! END PROGRAM main
!```
!
! - [test 1](|classes|TDGAlgorithm1/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(TDGAlgorithm1_), INTENT(INOUT) :: obj
    !! time integration object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Free the arrays and reset the object
!
! The routine deallocates all coefficient arrays and their flags. It
! sets the name to "TDG1" and `nrow`, `ncol` to zero. It marks the
! object as not initiated. Calling it twice is safe.
!
! Changes:
!   - 2026-12-05: Deallocates the arrays instead of setting them to
!     zero.
!
! Examples
!
!```fortran
! PROGRAM main
! USE BaseType, ONLY: ElemShapeData_
! USE TDGAlgorithm1_Class, ONLY: TDGAlgorithm1_
! USE Test_Method, ONLY: OK
! IMPLICIT NONE
!
! TYPE(TDGAlgorithm1_) :: obj
! TYPE(ElemShapeData_) :: elemsd, facetElemsd
!
! ! elemsd, facetElemsd: shape data of the time element and its facets,
! ! see the test for a helper that builds them
!
! CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
! CALL obj%DEALLOCATE()
! CALL OK(.NOT. obj%IsInitiated(), "not initiated")
! CALL OK(.NOT. ALLOCATED(obj%mt), "mt not allocated")
!
! END PROGRAM main
!```
!
! - [test 1](|classes|TDGAlgorithm1/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(TDGAlgorithm1_), INTENT(INOUT) :: obj
    !! time integration object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Import from a toml table
!
! `TDGAlgorithm1_` has no parameters, so the routine reads no keys. It
! only resets the object. The kernel then calls `Initiate` with the
! shape data of the time element.
!
! Examples
!
! - [test 1](|classes|TDGAlgorithm1/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(TDGAlgorithm1_), INTENT(INOUT) :: obj
    !! time integration object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the algorithm
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-08
! summary: Import from a toml file
!
! The routine reads the toml file, finds the table `tomlName`, and calls
! [[obj_ImportFromToml1]] with it. The table must exist.
!
! Examples
!
! - [test 1](|classes|TDGAlgorithm1/examples/ImportFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(TDGAlgorithm1_), INTENT(INOUT) :: obj
    !! time integration object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table of the algorithm
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file, open
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file, used when afile is absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if present, print the table in debug mode
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TDGAlgorithm1_Class
