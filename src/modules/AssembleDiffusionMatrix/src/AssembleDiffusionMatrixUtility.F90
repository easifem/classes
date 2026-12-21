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
! summary: Routines that assemble diffusion matrices into matrix fields
!
! This module assembles the diffusion (stiffness) matrix of a scalar
! field into a `MatrixField_`. The generic interface
! `ScalarFieldAssembleDiffusionMatrix` is public.

MODULE AssembleDiffusionMatrixUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MatrixField_Class, ONLY: MatrixField_
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
IMPLICIT NONE

PRIVATE
PUBLIC :: ScalarFieldAssembleDiffusionMatrix

!----------------------------------------------------------------------------
!                       ScalarFieldAssembleDiffusionMatrix@ScalarFieldMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Assembles the diffusion matrix of a scalar field
!
! Adds `scale * K` to `tanmat`. The matrix `K` is the diffusion matrix
! of the scalar field `nodeField` with the coefficient `diffCoeffField`.
!
! The routine takes the mesh and the finite element spaces from
! `nodeField`. It loops over all elements of the mesh.
! For each element it reads the diffusion coefficient from
! `diffCoeffField` and adds the element matrix to `tanmat`.
!
! If `reset` is true, the routine sets `tanmat` to zero first.
! Otherwise it adds to the current values of `tanmat`.
!
! @note
! `diffCoeffField` must be a scalar mesh field on the mesh of
! `nodeField`. It can be constant, or defined at the quadrature points or
! at the nodes. The values of a nodal field are interpolated to the
! quadrature points.
! @endnote
!
! Changes:
!   - 2026-12-21: Fixed the reading of `diffCoeffField`, accept a nodal
!     field that varies in space
!
! Formula:
!   $$ K_{IJ} = \int_\Omega k \, \nabla N_I \cdot \nabla N_J \, dx $$
!
! Examples
!
! - [test 1](|classes|AssembleDiffusionMatrix/examples/ScalarFieldAssembleDiffusionMatrix_test_1.F90)
!   constant coefficient on a two-element quadrangle mesh, with and
!   without reset
! - [test 2](|classes|AssembleDiffusionMatrix/examples/ScalarFieldAssembleDiffusionMatrix_test_2.F90)
!   coefficient that varies in space, at the nodes and at the quadrature
!   points

INTERFACE ScalarFieldAssembleDiffusionMatrix
  MODULE SUBROUTINE ScalarFieldAssembleDiffusionMatrix1( &
    tanmat, nodeField, diffCoeffField, reset, scale)
    CLASS(MatrixField_), INTENT(INOUT) :: tanmat
    !! matrix field to assemble into
    CLASS(ScalarField_), INTENT(INOUT) :: nodeField
    !! scalar field that provides the mesh and the finite element spaces
    CLASS(MeshField_), INTENT(INOUT) :: diffCoeffField
    !! diffusion coefficient `k`, a scalar mesh field
    LOGICAL(LGT), INTENT(IN) :: reset
    !! if true, the routine sets `tanmat` to zero before the assembly
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies the assembled matrix
  END SUBROUTINE ScalarFieldAssembleDiffusionMatrix1
END INTERFACE ScalarFieldAssembleDiffusionMatrix

END MODULE AssembleDiffusionMatrixUtility
