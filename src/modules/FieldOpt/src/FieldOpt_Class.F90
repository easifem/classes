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

MODULE FieldOpt_Class
USE GlobalData, ONLY: I4B, Constant, Space, Time, SpaceTime, &
                      DOF_FMT, NODES_FMT, NodesToDOF, DOFToNodes, NONE
USE ExceptionHandler_Class, ONLY: e
USE StringUtility, ONLY: UpperCase
USE Display_Method, ONLY: Tostring
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt

IMPLICIT NONE

PRIVATE
PUBLIC :: FieldOpt_, TypeFieldOpt

CHARACTER(*), PARAMETER :: modName = "FieldOpt_Class"

INTEGER(I4B), PARAMETER, PUBLIC :: FIELD_TYPE_NORMAL = 100
!! Id of a normal field
INTEGER(I4B), PARAMETER, PUBLIC :: FIELD_TYPE_CONSTANT = Constant
!! Id of a constant field
INTEGER(I4B), PARAMETER, PUBLIC :: FIELD_TYPE_SPACE = Space
!! Id of a field that depends on space
INTEGER(I4B), PARAMETER, PUBLIC :: FIELD_TYPE_TIME = Time
!! Id of a field that depends on time
INTEGER(I4B), PARAMETER, PUBLIC :: FIELD_TYPE_SPACETIME = SpaceTime
!! Id of a field that depends on space and time
INTEGER(I4B), PARAMETER, PUBLIC :: FIELD_TYPE_CONSTANT_SPACE = Time
!! Id of a field that is constant in space; alias of `FIELD_TYPE_TIME`
INTEGER(I4B), PARAMETER, PUBLIC :: FIELD_TYPE_CONSTANT_TIME = Space
!! Id of a field that is constant in time; alias of `FIELD_TYPE_SPACE`

!----------------------------------------------------------------------------
!                                                                  FieldOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-14
! summary: Options for field variables
!
! This type holds the integer ids and the names used to describe a
! field. All components have default values, so use the constant
! [[TypeFieldOpt]] instead of building an object.
!
! The components fall into four groups.
!
! 1. Ids of the field type: `normal`, `constant`, `space`, `time`,
!    `spaceTime`, `constantSpace` and `constantTime`.
! 2. Ids of the rank and other variable options: `scalar`, `vector`,
!    `matrix`, `nodal`, `quadrature`, `solutionDependent` and
!    `randomSpace`.
! 3. Names of the field types, in the components ending with `_char`.
! 4. Ids of the storage format and of the conversion between formats.
!
! @note
! `constantSpace` is an alias of `time`. A field that is constant in
! space can still vary in time. In the same way, `constantTime` is an
! alias of `space`. The aliases have no names of their own, so
! `ToString` returns `"TIME"` and `"SPACE"` for them.
! @endnote
!
! Changes:
!   - 2026-12-15: Removed the unused components `constantSpace_char` and
!     `constantTime_char`

TYPE :: FieldOpt_
  INTEGER(I4B) :: normal = FIELD_TYPE_NORMAL
  !! Id of a normal field, which has one value for each node
  INTEGER(I4B) :: constantSpace = fevaropt%time
  !! Id of a field that is constant in space; alias of `time`
  INTEGER(I4B) :: constantTime = fevaropt%space
  !! Id of a field that is constant in time; alias of `space`
  INTEGER(I4B) :: constant = fevaropt%constant
  !! Id of a constant field
  INTEGER(I4B) :: space = fevaropt%space
  !! Id of a field that depends on space
  INTEGER(I4B) :: time = fevaropt%time
  !! Id of a field that depends on time
  INTEGER(I4B) :: spaceTime = fevaropt%spaceTime
  !! Id of a field that depends on space and time
  INTEGER(I4B) :: scalar = fevaropt%scalar
  !! Id of the scalar rank
  INTEGER(I4B) :: vector = fevaropt%vector
  !! Id of the vector rank
  INTEGER(I4B) :: matrix = fevaropt%matrix
  !! Id of the matrix rank
  INTEGER(I4B) :: nodal = fevaropt%nodal
  !! Id of the storage with values at the nodes
  INTEGER(i4b) :: quadrature = fevaropt%quadrature
  !! Id of the storage with values at the quadrature points
  INTEGER(I4B) :: solutionDependent = fevaropt%solutionDependent
  !! Id of a variable that depends on the solution
  INTEGER(I4B) :: randomSpace = fevaropt%randomSpace
  !! Id of a variable that is random in space
  CHARACTER(6) :: normal_char = "NORMAL"
  !! Name of `normal`
  CHARACTER(8) :: constant_char = "CONSTANT"
  !! Name of `constant`
  CHARACTER(5) :: space_char = "SPACE"
  !! Name of `space`
  CHARACTER(4) :: time_char = "TIME"
  !! Name of `time`
  CHARACTER(9) :: spaceTime_char = "SPACETIME"
  !! Name of `spaceTime`
  CHARACTER(5) :: default_nodalValueType_char = "SPACE"
  !! Default name of the nodal value type
  INTEGER(I4B) :: storageFormatDOF = DOF_FMT
  !! Id of the storage format `DOF_FMT`
  INTEGER(I4B) :: storageFormatNodes = NODES_FMT
  !! Id of the storage format `NODES_FMT`
  INTEGER(I4B) :: conversionNodesToDOF = NodesToDOF
  !! Id of the conversion from nodes format to DOF format
  INTEGER(I4B) :: conversionDOFToNodes = DOFToNodes
  !! Id of the conversion from DOF format to nodes format
  INTEGER(I4B) :: conversionNone = NONE
  !! Id of no conversion

CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: ToString => obj_ToString
    !! Converts the id of a field type to its name
  PROCEDURE, PUBLIC, PASS(obj) :: ToNumber => obj_ToNumber
    !! Converts the name of a field type to its id
  PROCEDURE, PUBLIC, PASS(obj) :: RankToString => obj_RankToString
  !! Converts the rank id to its name
END TYPE FieldOpt_

!----------------------------------------------------------------------------
!                                                                TypeFieldOpt
!----------------------------------------------------------------------------

TYPE(FieldOpt_), PARAMETER :: TypeFieldOpt = FieldOpt_()
!! Constant `FieldOpt_` object with all default values.
!! Use it to read the ids and names, for example `TypeFieldOpt%space`.

CONTAINS

!----------------------------------------------------------------------------
!                                                               obj_ToString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-14
! summary:  Converts the id of a field type to its name
!
! This function returns the name that belongs to `id`.
! The name is in capital letters.
!
! The accepted ids are `FIELD_TYPE_NORMAL`, `FIELD_TYPE_CONSTANT`,
! `FIELD_TYPE_SPACE`, `FIELD_TYPE_TIME` and `FIELD_TYPE_SPACETIME`.
!
! @note
! Any other `id` raises an error.
! @endnote
!
! @note
! `FIELD_TYPE_CONSTANT_SPACE` is an alias of `FIELD_TYPE_TIME`, so its
! name is `"TIME"`. `FIELD_TYPE_CONSTANT_TIME` is an alias of
! `FIELD_TYPE_SPACE`, so its name is `"SPACE"`.
! @endnote
!
! Examples
!
! - [test 1](|classes|FieldOpt/examples/ToString_test_1.F90)
!
! See also: [[FieldOpt_:ToNumber]], [[FieldOpt_:RankToString]]

FUNCTION obj_ToString(obj, id) RESULT(RESULT)
  CLASS(FieldOpt_) :: obj
  !! Field options object
  INTEGER(I4B), INTENT(IN) :: id
  !! Id of the field type
  CHARACTER(:), ALLOCATABLE :: RESULT
  !! Name of the field type, in capital letters

  ! internal variables

  CHARACTER(*), PARAMETER :: myName = "obj_ToString()"

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  SELECT CASE (id)
  CASE (FIELD_TYPE_NORMAL)
    RESULT = obj%normal_char
  CASE (FIELD_TYPE_CONSTANT)
    RESULT = obj%constant_char
  CASE (FIELD_TYPE_SPACE)
    RESULT = obj%space_char
  CASE (FIELD_TYPE_TIME)
    RESULT = obj%time_char
  CASE (FIELD_TYPE_SPACETIME)
    RESULT = obj%spaceTime_char
  CASE DEFAULT
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      'No case found for id = '//Tostring(id))
  END SELECT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END FUNCTION obj_ToString

!----------------------------------------------------------------------------
!                                                               obj_ToNumber
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-14
! summary: Converts the name of a field type to its id
!
! This function returns the id that belongs to `name`.
! The comparison ignores case.
!
! The accepted names are `"NORMAL"`, `"CONSTANT"`, `"SPACE"`, `"TIME"`,
! `"SPACETIME"`, `"CONSTANTSPACE"` and `"CONSTANTTIME"`.
!
! @note
! Any other `name` raises an error.
! @endnote
!
! @note
! `"CONSTANTSPACE"` is an alias of `"TIME"`, and `"CONSTANTTIME"` is an
! alias of `"SPACE"`. Each alias gives the same id as the other name.
! `ToString` does not return the alias names.
! @endnote
!
! Examples
!
! - [test 1](|classes|FieldOpt/examples/ToNumber_test_1.F90)
!
! See also: [[FieldOpt_:ToString]], [[FieldOpt_:RankToString]]

FUNCTION obj_ToNumber(obj, name) RESULT(RESULT)
  CLASS(FieldOpt_) :: obj
  !! Field options object
  CHARACTER(*), INTENT(IN) :: name
  !! Name of the field type, in any letter case
  INTEGER(I4B) :: RESULT
  !! Id of the field type

  ! internal variables
  CHARACTER(*), PARAMETER :: myName = "obj_ToNumber()"

  CHARACTER(:), ALLOCATABLE :: nameUpper

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ! Convert the name to upper case
  nameUpper = UpperCase(name)

  SELECT CASE (nameUpper)

  CASE ("NORMAL")
    RESULT = obj%normal
  CASE ("CONSTANT")
    RESULT = obj%constant
  CASE ("SPACE")
    RESULT = obj%space
  CASE ("TIME")
    RESULT = obj%time
  CASE ("SPACETIME")
    RESULT = obj%spaceTime
  CASE ("CONSTANTSPACE")
    RESULT = obj%constantSpace
  CASE ("CONSTANTTIME")
    RESULT = obj%constantTime
  CASE DEFAULT
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      'No case found for name = '//nameUpper)
  END SELECT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END FUNCTION obj_ToNumber

!----------------------------------------------------------------------------
!                                                           obj_RankToString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-14
! summary:  Converts the rank id of a field to its name
!
! This function returns `"SCALAR"`, `"VECTOR"` or `"MATRIX"`.
! The rank ids are the components `scalar`, `vector` and `matrix` of
! [[FieldOpt_]].
!
! @note
! Any other `id` raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|FieldOpt/examples/RankToString_test_1.F90)
!
! See also: [[FieldOpt_:ToString]], [[FieldOpt_:ToNumber]]

FUNCTION obj_RankToString(obj, id) RESULT(RESULT)
  CLASS(FieldOpt_) :: obj
  !! Field options object
  INTEGER(I4B), INTENT(IN) :: id
  !! Rank id: `obj%scalar`, `obj%vector` or `obj%matrix`
  CHARACTER(:), ALLOCATABLE :: RESULT
  !! Name of the rank, in capital letters

  ! internal variables

  CHARACTER(*), PARAMETER :: myName = "obj_RankToString()"

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  SELECT CASE (id)
  CASE (TypeFieldOpt%scalar)
    RESULT = "SCALAR"
  CASE (TypeFieldOpt%vector)
    RESULT = "VECTOR"
  CASE (TypeFieldOpt%matrix)
    RESULT = "MATRIX"
  CASE DEFAULT
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      'No case found for id = '//Tostring(id))
  END SELECT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END FUNCTION obj_RankToString

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE FieldOpt_Class
