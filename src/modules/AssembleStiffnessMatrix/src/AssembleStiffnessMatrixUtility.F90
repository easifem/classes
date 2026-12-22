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
! summary: Assembles global stiffness matrices from fields
!
! This module assembles the global tangent (stiffness) matrix of a
! problem.
! It loops over the mesh elements and adds each element matrix to a
! [[MatrixField_]].
! At present it provides `VectorFieldAssembleStiffnessMatrix` for
! isotropic linear elasticity.

MODULE AssembleStiffnessMatrixUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MatrixField_Class, ONLY: MatrixField_
USE MeshField_Class, ONLY: MeshField_
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

PRIVATE
PUBLIC :: VectorFieldAssembleStiffnessMatrix

!----------------------------------------------------------------------------
!                       VectorFieldAssembleStiffnessMatrix@VectorFieldMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Assembles the elasticity stiffness matrix of a vector field
!
! This routine adds the stiffness matrix of an isotropic linear elastic
! material to `tanmat`.
! The mesh and the finite elements come from `nodeField`.
! The routine works element by element.
! It multiplies each element matrix by `scale` and adds it to `tanmat`.
!
! Two mesh fields, `lambdaField` and `muField`, define the material.
! By default they hold the first Lame parameter and the shear modulus.
! Set `islambdaYoungsModulus` to `.TRUE.` to pass Young's modulus in
! `lambdaField` instead.
!
! If `reset` is `.TRUE.`, the routine sets `tanmat` to zero first.
! Otherwise it adds to the values already in `tanmat`.
!
! @note
! Initialize `nodeField` first, because the routine reads its `fedof`
! and `geofedof`.
! Initialize `tanmat` for the same degrees of freedom.
! The number of space components of `nodeField` must equal the space
! dimension of the mesh. A debug build checks this.
! @endnote
!
! @note
! `lambdaField` and `muField` must be scalar mesh fields on the mesh of
! `nodeField`. Each can be constant, or defined at the quadrature points
! or at the nodes. The values of a nodal field are interpolated to the
! quadrature points.
! @endnote
!
! Changes:
!   - 2026-12-21: Fixed the reading of `lambdaField` and `muField`,
!     accept nodal fields that vary in space
!
! Examples
!
! - [test 1](|classes|AssembleStiffnessMatrix/examples/VectorFieldAssembleStiffnessMatrix_test_1.F90)
!   constant material
! - [test 2](|classes|AssembleStiffnessMatrix/examples/VectorFieldAssembleStiffnessMatrix_test_2.F90)
!   material that varies in space, at the nodes and at the quadrature
!   points
!
! See also: [[StiffnessMatrix_]]

INTERFACE VectorFieldAssembleStiffnessMatrix
  MODULE SUBROUTINE VectorFieldAssembleStiffnessMatrix1( &
    tanmat, nodeField, lambdaField, muField, reset, scale, &
    islambdaYoungsModulus)
    CLASS(MatrixField_), INTENT(INOUT) :: tanmat
    !! global stiffness matrix, the routine adds the result to it
    CLASS(VectorField_), INTENT(INOUT) :: nodeField
    !! vector field that defines the mesh and the degrees of freedom
    CLASS(MeshField_), INTENT(INOUT) :: lambdaField, muField
    !! `lambdaField` is the first Lame parameter, or Young's modulus if
    !! `islambdaYoungsModulus` is true.
    !! `muField` is the shear modulus.
    !! The routine reads both fields element by element.
    LOGICAL(LGT), INTENT(IN) :: reset
    !! if true, the routine sets `tanmat` to zero before assembly
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies every element matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islambdaYoungsModulus
    !! if true, `lambdaField` holds Young's modulus; default false
  END SUBROUTINE VectorFieldAssembleStiffnessMatrix1
END INTERFACE VectorFieldAssembleStiffnessMatrix

END MODULE AssembleStiffnessMatrixUtility
