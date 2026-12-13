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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Assembles finite element mass matrices into a matrix field
!
! This module adds the mass matrix of a mesh to a [[MatrixField_]].
! It loops over all elements of the mesh. For each element, it computes
! the element mass matrix and adds it to the global matrix.
!
! The generic routines are:
!
! - `ScalarFieldAssembleMassMatrix` for a [[ScalarField_]]
! - `VectorFieldAssembleMassMatrix` for a [[VectorField_]]
!
! Both take the finite element space and the mesh from `nodeField`.
! The mass density comes from a [[MeshField_]] or, for the scalar
! field, defaults to 1.

MODULE AssembleMassMatrixUtility
USE GlobalData, ONLY: DFP, LGT, I4B
USE ExceptionHandler_Class, ONLY: e
USE MatrixField_Class, ONLY: MatrixField_
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
USE VectorField_Class, ONLY: VectorField_
USE FieldOpt_Class, ONLY: TypeFieldOpt
IMPLICIT NONE

PRIVATE
PUBLIC :: ScalarFieldAssembleMassMatrix
PUBLIC :: VectorFieldAssembleMassMatrix

CHARACTER(*), PARAMETER :: modName = "AssembleMassMatrixUtility"

!----------------------------------------------------------------------------
!                                                                 DefaultOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Named constants used by the mass matrix routines
!
! This type holds frequently used numbers, logical values and storage
! formats. Each component has a default value, so `DefaultOpt_()` gives
! the constants. The type is not public. Only the submodules use it.

TYPE :: DefaultOpt_
  REAL(DFP) :: one = 1.0_DFP
  !! the number 1
  REAL(DFP) :: zero = 0.0_DFP
  !! the number 0
  REAL(DFP) :: minus_one = -1.0_DFP
  !! the number -1
  REAL(DFP) :: half = 0.5_DFP
  !! the number 0.5
  LOGICAL(LGT) :: yes = .TRUE.
  !! the logical value `.TRUE.`
  LOGICAL(LGT) :: no = .FALSE.
  !! the logical value `.FALSE.`
  INTEGER(I4B) :: storageFormatDOF = TypeFieldOpt%storageFormatDOF
  !! storage format by degrees of freedom, from `TypeFieldOpt`
  INTEGER(I4B) :: storageFormatNodes = TypeFieldOpt%storageFormatNodes
  !! storage format by nodes, from `TypeFieldOpt`
END TYPE DefaultOpt_

!----------------------------------------------------------------------------
!                       ScalarFieldAssembleMassMatrix@ScalarFieldMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-08
! summary: Adds the mass matrix of a scalar field, with a mass density
!
! Adds `scale` times the mass matrix to `tanmat`. The mass matrix uses
! the mass density in `massDensityField`.
!
! The routine does the following.
!
! 1. If `reset` is true, it sets `tanmat` to zero.
! 2. For each element, it computes the element mass matrix.
! 3. It multiplies the element matrix by `scale` and adds it to `tanmat`.
!
! The finite element space and the mesh come from `nodeField`.
!
! @note
! `massDensityField` must be a scalar mesh field defined at the
! quadrature points (`defineOn` is quadrature). It can be constant.
! A field defined at the nodes is not interpolated: debug builds stop
! with an error.
! @endnote
!
! Examples
!
! - [test 2](|classes|AssembleMassMatrix/examples/ScalarFieldAssembleMassMatrix_test_2.F90)
!
! See also: [[ScalarFieldAssembleMassMatrix2]]

INTERFACE ScalarFieldAssembleMassMatrix
  MODULE SUBROUTINE ScalarFieldAssembleMassMatrix1( &
    tanmat, nodeField, massDensityField, reset, scale)
    CLASS(MatrixField_), INTENT(INOUT) :: tanmat
    !! Matrix field to assemble
    CLASS(ScalarField_), INTENT(INOUT) :: nodeField
    !! Scalar field that gives the `fedof`, `geofedof` and mesh
    CLASS(MeshField_), INTENT(INOUT) :: massDensityField
    !! Mass density, one scalar value per quadrature point of each element
    LOGICAL(LGT), INTENT(IN) :: reset
    !! If true, `tanmat` is set to zero before assembly
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies the mass matrix before it is added
  END SUBROUTINE ScalarFieldAssembleMassMatrix1
END INTERFACE ScalarFieldAssembleMassMatrix

!----------------------------------------------------------------------------
!                       ScalarFieldAssembleMassMatrix@ScalarFieldMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds the mass matrix of a scalar field, with unit density
!
! Adds `scale` times the mass matrix to `tanmat`. The mass density is 1.
!
! The routine does the following.
!
! 1. If `reset` is true, it sets `tanmat` to zero.
! 2. For each element, it computes the element mass matrix.
! 3. It multiplies the element matrix by `scale` and adds it to `tanmat`.
!
! The finite element space and the mesh come from `nodeField`.
!
! Examples
!
! - [test 1](|classes|AssembleMassMatrix/examples/ScalarFieldAssembleMassMatrix_test_1.F90)
!
! See also: [[ScalarFieldAssembleMassMatrix1]]

INTERFACE ScalarFieldAssembleMassMatrix
  MODULE SUBROUTINE ScalarFieldAssembleMassMatrix2( &
    tanmat, nodeField, reset, scale)
    CLASS(MatrixField_), INTENT(INOUT) :: tanmat
    !! Matrix field to assemble
    CLASS(ScalarField_), INTENT(INOUT) :: nodeField
    !! Scalar field that gives the `fedof`, `geofedof` and mesh
    LOGICAL(LGT), INTENT(IN) :: reset
    !! If true, `tanmat` is set to zero before assembly
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies the mass matrix before it is added
  END SUBROUTINE ScalarFieldAssembleMassMatrix2
END INTERFACE ScalarFieldAssembleMassMatrix

!----------------------------------------------------------------------------
!                       VectorFieldAssembleMassMatrix@VectorFieldMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-13
! summary: Adds the mass matrix of a vector field, with a mass density
!
! Adds `scale` times the mass matrix to `tanmat`. The mass matrix uses
! the mass density in `massDensityField`.
!
! The routine does the following.
!
! 1. If `reset` is true, it sets `tanmat` to zero.
! 2. For each element, it computes the element mass matrix. The matrix
!    has one block per space component of `nodeField`.
! 3. It multiplies the element matrix by `scale` and adds it to `tanmat`.
!
! The finite element space and the mesh come from `nodeField`.
!
! @note
! `massDensityField` must be a scalar mesh field defined at the
! quadrature points (`defineOn` is quadrature). It can be constant.
! A field defined at the nodes is not interpolated: debug builds stop
! with an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|AssembleMassMatrix/examples/VectorFieldAssembleMassMatrix_test_1.F90)

INTERFACE VectorFieldAssembleMassMatrix
  MODULE SUBROUTINE VectorFieldAssembleMassMatrix1( &
    tanmat, nodeField, massDensityField, reset, scale)
    CLASS(MatrixField_), INTENT(INOUT) :: tanmat
    !! Matrix field to assemble
    CLASS(VectorField_), INTENT(INOUT) :: nodeField
    !! Vector field that gives the `fedof`, `geofedof`, mesh and the
    !! number of space components
    CLASS(MeshField_), INTENT(INOUT) :: massDensityField
    !! Mass density, one scalar value per quadrature point of each element
    LOGICAL(LGT), INTENT(IN) :: reset
    !! If true, `tanmat` is set to zero before assembly
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies the mass matrix before it is added
  END SUBROUTINE VectorFieldAssembleMassMatrix1
END INTERFACE VectorFieldAssembleMassMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AssembleMassMatrixUtility
