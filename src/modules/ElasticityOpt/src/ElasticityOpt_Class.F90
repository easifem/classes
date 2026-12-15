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
!

MODULE ElasticityOpt_Class
USE GlobalData, ONLY: I4B, DFP, LGT
IMPLICIT NONE

PRIVATE
PUBLIC :: ElasticityOpt_
PUBLIC :: TypeElasticityOpt

CHARACTER(*), PARAMETER :: modName = "ElasticityOpt_Class"

!----------------------------------------------------------------------------
!                                                              ElasticityOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-30
! summary: Options for elasticity models
!
! This type holds the integer codes and the short names of the
! elasticity models. All components have default values and are
! constants in practice. Use the parameter [[TypeElasticityOpt]]
! instead of declaring your own variable.
!
! Examples
!
! - [test 1](|classes|ElasticityOpt/examples/ToNumber_test_1.F90)
! - [test 2](|classes|ElasticityOpt/examples/ToString_test_1.F90)
! - [test 3](|classes|ElasticityOpt/examples/ToNumber_test_2.F90)
! - [test 4](|classes|ElasticityOpt/examples/ToString_test_2.F90)

TYPE :: ElasticityOpt_
  INTEGER(I4B) :: isotropic = 1
    !! code of the isotropic model
  INTEGER(I4B) :: anisotropic = 2
    !! code of the anisotropic model
  INTEGER(I4B) :: orthotropic = 3
    !! code of the orthotropic model
  INTEGER(I4B) :: transIsotropic = 4
    !! code of the transversely isotropic model
  INTEGER(I4B) :: size_c_plane_stress = 3
    !! size of the elasticity matrix in plane stress
  INTEGER(I4B) :: size_c_plane_strain = 3
    !! size of the elasticity matrix in plane strain
  CHARACTER(3) :: isotropic_char = "ISO"
    !! short name of the isotropic model
  CHARACTER(5) :: anisotropic_char = "ANISO"
    !! short name of the anisotropic model
  CHARACTER(5) :: orthotropic_char = "ORTHO"
    !! short name of the orthotropic model
  CHARACTER(5) :: transIsotropic_char = "TRANS"
    !! short name of the transversely isotropic model
  INTEGER(I4B) :: nIsotropicProps = 2
    !! size of the parameters of isotropic linear elasticity,
    !! `[bulkModulus, shearModulus]`
  INTEGER(I4B) :: indxBulkModulus = 1
    !! index of the bulk modulus in the isotropic parameters
  INTEGER(I4B) :: indxShearModulus = 2
    !! index of the shear modulus in the isotropic parameters
  INTEGER(I4B) :: nIsotropicInput = 5
    !! number of isotropic elastic constants accepted as inputs:
    !! `youngsModulus`, `poissonRatio`, `bulkModulus`, `shearModulus`,
    !! `lambda`
  INTEGER(I4B) :: nOrthotropicProps = 9
    !! size of the parameters of orthotropic linear elasticity: three
    !! Young's moduli, three Poisson's ratios and three shear moduli
  INTEGER(I4B) :: nTransIsotropicProps = 5
    !! size of the parameters of transversely isotropic linear elasticity
  INTEGER(I4B) :: nAnisotropicProps = 21
    !! size of the parameters of anisotropic linear elasticity, the upper
    !! triangle of the 6x6 elastic tangent

CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: ToNumber => obj_ToNumber
    !! Convert name of elasticity type to number
  PROCEDURE, PUBLIC, PASS(obj) :: ToString => obj_ToString
    !! Convert integer elasticity name to string
END TYPE ElasticityOpt_

!----------------------------------------------------------------------------
!                                                         TypeElasticityOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Constant of type [[ElasticityOpt_]] with the default values
!
! Use it to read the elasticity codes, for example
! `TypeElasticityOpt%isotropic`, and to call `ToNumber` and `ToString`.

TYPE(ElasticityOpt_), PARAMETER :: TypeElasticityOpt = ElasticityOpt_()

!----------------------------------------------------------------------------
!                                                                   ToNumber
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary: Returns the number of an elasticity model from its name
!
! The function compares the whole `name` with the names in the table.
! It ignores case and trailing blanks.
! It returns the matching code of the type [[ElasticityOpt_]].
!
! | Names | Result |
! |---|---|
! | `ISO`, `ISOTROPIC` | `obj%isotropic` |
! | `ANISO`, `ANISOTROPIC` | `obj%anisotropic` |
! | `ORTHO`, `ORTHOTROPIC` | `obj%orthotropic` |
! | `TRANS`, `TRANSISOTROPIC` | `obj%transIsotropic` |
! | `TRANSVERSELYISOTROPIC` | `obj%transIsotropic` |
!
! @note
! For any other name, also an empty one, the function returns 0.
! In debug builds, it also raises an error.
! @endnote
!
! Changes:
!   - 2026-12-15: Compare the whole name instead of two letters
!
! Returns:
!   ans : INTEGER(I4B) - code of the elasticity model
!
! Examples
!
! - [test 1](|classes|ElasticityOpt/examples/ToNumber_test_1.F90)
! - [test 2](|classes|ElasticityOpt/examples/ToNumber_test_2.F90)
!
! See also: [[ElasticityOpt_:ToString]]

INTERFACE
  MODULE FUNCTION obj_ToNumber(obj, name) RESULT(ans)
    CLASS(ElasticityOpt_), INTENT(IN) :: obj
    !! elasticity options
    CHARACTER(*), INTENT(IN) :: name
    !! name of the model, for example `"ISO"` or `"Orthotropic"`
    INTEGER(I4B) :: ans
    !! code of the elasticity model
  END FUNCTION obj_ToNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    ToString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary: Returns the short name of an elasticity model from its number
!
! The function returns the short name that belongs to `code`.
! The names are `"ISO"`, `"ANISO"`, `"ORTHO"` and `"TRANS"`.
!
! @note
! For any other code, `ans` stays unallocated in release builds.
! In debug builds, the function raises an error.
! @endnote
!
! Changes:
!   - 2026-12-15: Rename the argument `name` to `code`
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - short name of the model
!
! Examples
!
! - [test 1](|classes|ElasticityOpt/examples/ToString_test_1.F90)
! - [test 2](|classes|ElasticityOpt/examples/ToString_test_2.F90)
!
! See also: [[ElasticityOpt_:ToNumber]]

INTERFACE
  MODULE FUNCTION obj_ToString(obj, code) RESULT(ans)
    CLASS(ElasticityOpt_), INTENT(IN) :: obj
    !! elasticity options
    INTEGER(I4B), INTENT(IN) :: code
    !! code of the model, for example `obj%isotropic`
    CHARACTER(:), ALLOCATABLE :: ans
    !! short name of the model
  END FUNCTION obj_ToString
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ElasticityOpt_Class
