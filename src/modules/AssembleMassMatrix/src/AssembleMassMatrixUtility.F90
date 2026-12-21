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
! The mass density comes from a [[MeshField_]]. Without it, the mass
! density is 1.

MODULE AssembleMassMatrixUtility
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MatrixField_Class, ONLY: MatrixField_
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

PRIVATE
PUBLIC :: ScalarFieldAssembleMassMatrix
PUBLIC :: VectorFieldAssembleMassMatrix

!----------------------------------------------------------------------------
!                                        AssembleMassMatrix_@ElementMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Loop over the elements, shared by all routines of this module
!
! Adds `scale` times the mass matrix of `nodeField` to `tanmat`. The
! element matrix has `spaceCompo` equal blocks on its diagonal.
! If `massDensityField` is absent, the mass density is 1.

INTERFACE
  MODULE SUBROUTINE AssembleMassMatrix_( &
    tanmat, nodeField, spaceCompo, reset, scale, massDensityField)
    CLASS(MatrixField_), INTENT(INOUT) :: tanmat
    !! Matrix field to assemble
    CLASS(AbstractNodeField_), INTENT(INOUT) :: nodeField
    !! Field that gives the `fedof`, `geofedof` and mesh
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! Number of space components of `nodeField`
    LOGICAL(LGT), INTENT(IN) :: reset
    !! If true, `tanmat` is set to zero before assembly
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies the mass matrix before it is added
    CLASS(MeshField_), OPTIONAL, INTENT(INOUT) :: massDensityField
    !! Mass density, a scalar mesh field
  END SUBROUTINE AssembleMassMatrix_
END INTERFACE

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
! `massDensityField` must be a scalar mesh field on the mesh of
! `nodeField`. It can be constant, or defined at the quadrature points or
! at the nodes. The values of a nodal field are interpolated to the
! quadrature points.
! @endnote
!
! Changes:
!   - 2026-12-21: Accept a density that is defined at the nodes
!
! Examples
!
! - [test 2](|classes|AssembleMassMatrix/examples/ScalarFieldAssembleMassMatrix_test_2.F90)
!   constant density
! - [test 3](|classes|AssembleMassMatrix/examples/ScalarFieldAssembleMassMatrix_test_3.F90)
!   density that varies in space, for elements of order 1 and 2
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
    !! Mass density, a scalar mesh field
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
! `massDensityField` must be a scalar mesh field on the mesh of
! `nodeField`. It can be constant, or defined at the quadrature points or
! at the nodes. The values of a nodal field are interpolated to the
! quadrature points.
! @endnote
!
! Changes:
!   - 2026-12-21: Accept a density that is defined at the nodes
!
! Examples
!
! - [test 1](|classes|AssembleMassMatrix/examples/VectorFieldAssembleMassMatrix_test_1.F90)
!
! See also: [[VectorFieldAssembleMassMatrix2]]

INTERFACE VectorFieldAssembleMassMatrix
  MODULE SUBROUTINE VectorFieldAssembleMassMatrix1( &
    tanmat, nodeField, massDensityField, reset, scale)
    CLASS(MatrixField_), INTENT(INOUT) :: tanmat
    !! Matrix field to assemble
    CLASS(VectorField_), INTENT(INOUT) :: nodeField
    !! Vector field that gives the `fedof`, `geofedof`, mesh and the
    !! number of space components
    CLASS(MeshField_), INTENT(INOUT) :: massDensityField
    !! Mass density, a scalar mesh field
    LOGICAL(LGT), INTENT(IN) :: reset
    !! If true, `tanmat` is set to zero before assembly
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies the mass matrix before it is added
  END SUBROUTINE VectorFieldAssembleMassMatrix1
END INTERFACE VectorFieldAssembleMassMatrix

!----------------------------------------------------------------------------
!                       VectorFieldAssembleMassMatrix@VectorFieldMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Adds the mass matrix of a vector field, with unit density
!
! Adds `scale` times the mass matrix to `tanmat`. The mass density is 1.
! Otherwise it is the same as [[VectorFieldAssembleMassMatrix1]].
!
! Examples
!
! - [test 2](|classes|AssembleMassMatrix/examples/VectorFieldAssembleMassMatrix_test_2.F90)
!
! See also: [[VectorFieldAssembleMassMatrix1]]

INTERFACE VectorFieldAssembleMassMatrix
  MODULE SUBROUTINE VectorFieldAssembleMassMatrix2( &
    tanmat, nodeField, reset, scale)
    CLASS(MatrixField_), INTENT(INOUT) :: tanmat
    !! Matrix field to assemble
    CLASS(VectorField_), INTENT(INOUT) :: nodeField
    !! Vector field that gives the `fedof`, `geofedof`, mesh and the
    !! number of space components
    LOGICAL(LGT), INTENT(IN) :: reset
    !! If true, `tanmat` is set to zero before assembly
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies the mass matrix before it is added
  END SUBROUTINE VectorFieldAssembleMassMatrix2
END INTERFACE VectorFieldAssembleMassMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AssembleMassMatrixUtility
