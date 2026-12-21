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

MODULE StfemAlgorithm2FactoryUtility
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
IMPLICIT NONE
PRIVATE

PUBLIC :: StfemAlgorithm2Factory

!----------------------------------------------------------------------------
!                                                     StfemAlgorithm2Factory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-20
! summary: Creates an algorithm object, the type is read from a toml table
!
! Returns a pointer to a new object of a child of
! `AbstractStfemAlgorithm2_`.
! The type comes from the key `name` of `table`.
! If the key is missing, the name is `"UStfemAlgorithm2"`.
!
! The name is then handled as in [[StfemAlgorithm2Factory2]], so for an
! unknown name the result is not associated.
! The new object is not initiated.
!
! @note
! The caller owns the returned pointer and must deallocate it.
! @endnote
!
! Examples
!
! - [test 1](|classes|StfemAlgorithm2Factory/examples/StfemAlgorithm2Factory_test_1.F90)
!
! See also: [[StfemAlgorithm2Factory2]]

INTERFACE StfemAlgorithm2Factory
  MODULE FUNCTION StfemAlgorithm2Factory1(table) RESULT(ans)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table with the optional key `name`
    CLASS(AbstractStfemAlgorithm2_), POINTER :: ans
    !! pointer to the new algorithm object
  END FUNCTION StfemAlgorithm2Factory1
END INTERFACE StfemAlgorithm2Factory

!----------------------------------------------------------------------------
!                                                    StfemAlgorithm2Factory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-20
! summary: Creates an algorithm object, the type is given by a name
!
! Returns a pointer to a new object of a child of
! `AbstractStfemAlgorithm2_`.
! The function reads the first three characters of `name` and ignores
! their case.
!
! - `"UST"` gives a `UStfemAlgorithm2_` object.
! - `"VST"` gives a `VStfemAlgorithm2_` object.
! - `"LCV"` gives a `LCVStfemAlgorithm2_` object.
! - Any other name gives a result that is not associated, and raises an
!   error in debug builds. This includes a name shorter than three
!   characters, also an empty one.
!
! The new object is not initiated.
!
! @note
! The caller owns the returned pointer and must deallocate it.
! @endnote
!
! Examples
!
! - [test 1](|classes|StfemAlgorithm2Factory/examples/StfemAlgorithm2Factory_test_1.F90)
! - [test 2](|classes|StfemAlgorithm2Factory/examples/StfemAlgorithm2Factory_test_2.F90)
!   unknown and short names
! - [test 3](|classes|StfemAlgorithm2Factory/examples/StfemAlgorithm2Factory_test_3.F90)
!   the name `"LCV"`
!
! Changes:
!
!   - 2026-12-19: The name `"LCV"` gives a `LCVStfemAlgorithm2_`
!     object (#1772).
!   - 2026-12-18: A name shorter than three characters is allowed.
!     Before, the function read past the end of `name`.
!   - 2026-12-18: An unknown name gives a result that is not associated,
!     with an error in debug builds only (#1713). Before, it gave a
!     `UStfemAlgorithm2_` object without a message.
!
! See also: [[StfemAlgorithm2Factory1]]

INTERFACE StfemAlgorithm2Factory
  MODULE FUNCTION StfemAlgorithm2Factory2(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the algorithm, only its first three characters count
    !! Examples are `ustfem`, `vstfem` and `lcvstfem`.
    CLASS(AbstractStfemAlgorithm2_), POINTER :: ans
    !! pointer to the new algorithm object, not associated if `name`
    !! is unknown
  END FUNCTION StfemAlgorithm2Factory2
END INTERFACE StfemAlgorithm2Factory

END MODULE StfemAlgorithm2FactoryUtility
