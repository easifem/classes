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

MODULE CoordOpt_Class
USE GlobalData, ONLY: I4B, DFP, LGT

USE String_Class, ONLY: String
USE StringUtility, ONLY: Uppercase

IMPLICIT NONE

PRIVATE
PUBLIC :: CoordOpt_, TypeCoordOpt, &
          GetNSDFromID, GetNSDFromName, &
          GetCoordinateSystemName, GetCoordinateSystemID

!----------------------------------------------------------------------------
!                                                                  CoordOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-11
! summary:  This class contains options for coordinates
!
! This type holds the integer IDs of the supported coordinate systems.
! It also holds the default system, `default` and `default_char`,
! which is Cartesian.
! Use the parameter [[TypeCoordOpt]] to read them, for example
! `TypeCoordOpt%twoD`.
!
! The binding `ToNumber` converts a name into an ID.
! The module functions [[GetNSDFromID]], [[GetNSDFromName]],
! [[GetCoordinateSystemName]] and [[GetCoordinateSystemID]] work with
! these IDs.
!
! Examples
!
! - [test 1](|classes|CoordOpt/examples/ToNumber_test_1.F90)

TYPE :: CoordOpt_
  INTEGER(I4B) :: oneD_H = 1
  !! One dimensional problem in horizontal direction

  INTEGER(I4B) :: oneD_V = 2
  !! One dimensional problem in vertical direction

  INTEGER(I4B) :: twoD = 3
  !! Two dimension problem in Cartesian coordinate

  INTEGER(I4B) :: twoD_Axisym = 4
  !! Two dimension problem in Axis-Symmetric coordinate

  INTEGER(I4B) :: threeD = 5
  !! Three dimension problem in Cartesian Coordinate system

  INTEGER(I4B) :: planeStress = 6
  !! Two dimension plane stress problem

  INTEGER(I4B) :: planeStrain = 7
  !! Two dimension plane strain problem

  INTEGER(I4B) :: cartesian = 8
  !! Cartesian coordinates

  INTEGER(I4B) :: cylinderical = 9
  !! Cylinderical coordinates

  INTEGER(I4B) :: spherical = 10
  !! Sperical coordinates

  INTEGER(I4B) :: default = 8
  !! Default coordinate system

  CHARACTER(9) :: default_char = "CARTESIAN"
  !! default coordinate system

CONTAINS

  PROCEDURE, PUBLIC, PASS(obj) :: ToNumber => obj_ToNumber
  !! Converts a coordinate system name into its ID

END TYPE CoordOpt_

!----------------------------------------------------------------------------
!                                                               TypeCoordOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Constant of type [[CoordOpt_]] with the default IDs
!
! Use this constant to read the coordinate system IDs, for example
! `TypeCoordOpt%cartesian`.

TYPE(CoordOpt_), PARAMETER :: TypeCoordOpt = CoordOpt_()

!----------------------------------------------------------------------------
!                                                                   Methods
!----------------------------------------------------------------------------

CONTAINS

!----------------------------------------------------------------------------
!                                                                   ToNumber
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the integer ID of a coordinate system from its name
!
! This function converts a name into the matching ID of `obj`.
! It ignores the case of `name`.
!
! The valid names are the component names of [[CoordOpt_]] in upper
! case: `"ONED_H"`, `"ONED_V"`, `"TWOD"`, `"TWOD_AXISYM"`, `"THREED"`,
! `"PLANESTRESS"`, `"PLANESTRAIN"`, `"CARTESIAN"`, `"CYLINDERICAL"`
! and `"SPHERICAL"`.
! If the name is not in this list, the function returns
! `obj%cartesian`.
!
! @note
! These names differ from the names used by
! [[GetCoordinateSystemID]].
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - ID of the coordinate system
!
! Examples
!
! - [test 1](|classes|CoordOpt/examples/ToNumber_test_1.F90)
!
! See also: [[GetCoordinateSystemID]]

FUNCTION obj_ToNumber(obj, name) RESULT(ans)
  CLASS(CoordOpt_), INTENT(IN) :: obj
  !! coordinate options object
  CHARACTER(*), INTENT(IN) :: name
  !! name of the coordinate system, any case
  INTEGER(I4B) :: ans
  !! ID of the coordinate system

  ! Internal variables
  TYPE(String) :: astr

  ! main code
  astr = Uppercase(name)
  ans = obj%Cartesian
  SELECT CASE (astr%chars())
  CASE ("ONED_H")
    ans = obj%OneD_H
  CASE ("ONED_V")
    ans = obj%OneD_V
  CASE ("TWOD")
    ans = obj%TwoD
  CASE ("TWOD_AXISYM")
    ans = obj%TwoD_Axisym
  CASE ("THREED")
    ans = obj%ThreeD
  CASE ("PLANESTRESS")
    ans = obj%PlaneStress
  CASE ("PLANESTRAIN")
    ans = obj%PlaneStrain
  CASE ("CARTESIAN")
    ans = obj%Cartesian
  CASE ("CYLINDERICAL")
    ans = obj%Cylinderical
  CASE ("SPHERICAL")
    ans = obj%Spherical
  END SELECT
  astr = ""
END FUNCTION obj_ToNumber

!----------------------------------------------------------------------------
!                                                               GetNSDFromID
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the number of spatial dimensions from a system ID
!
! This function returns the number of spatial dimensions (nsd) of the
! coordinate system with ID `uid`.
!
! - `oneD_H` and `oneD_V` give 1.
! - `twoD`, `twoD_Axisym`, `planeStress` and `planeStrain` give 2.
! - Any other value gives 3.
!
! The IDs are components of [[CoordOpt_]].
!
! Returns:
!   ans : INTEGER(I4B) - number of spatial dimensions, 1, 2 or 3
!
! Examples
!
! - [test 1](|classes|CoordOpt/examples/GetNSDFromID_test_1.F90)
!
! See also: [[GetNSDFromName]]

FUNCTION GetNSDFromID(uid) RESULT(Ans)
  INTEGER(I4B), INTENT(IN) :: uid
  !! ID of the coordinate system
  INTEGER(I4B) :: ans
  !! number of spatial dimensions
  SELECT CASE (uid)
  CASE (TypeCoordOpt%oneD_H, TypeCoordOpt%oneD_V)
    ans = 1

  CASE (TypeCoordOpt%twoD, &
        TypeCoordOpt%twoD_Axisym, &
        TypeCoordOpt%planeStress, &
        TypeCoordOpt%planeStrain)
    ans = 2

  CASE DEFAULT
    ans = 3

  END SELECT
END FUNCTION GetNSDFromID

!----------------------------------------------------------------------------
!                                                             GetNSDFromName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the number of spatial dimensions from a system name
!
! This function returns the number of spatial dimensions (nsd) of a
! coordinate system. It reads only the first two characters of `name`,
! and ignores the case.
!
! - `"1D"` gives 1.
! - `"2D"`, `"AX"` and `"PL"` give 2.
! - Any other prefix gives 3.
!
! @note
! `name` must have at least two characters.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - number of spatial dimensions, 1, 2 or 3
!
! Examples
!
! - [test 1](|classes|CoordOpt/examples/GetNSDFromName_test_1.F90)
!
! See also: [[GetNSDFromID]]

FUNCTION GetNSDFromName(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the coordinate system, at least 2 characters
  INTEGER(I4B) :: ans
  !! number of spatial dimensions
  CHARACTER(2) :: astr

  astr = Uppercase(name(1:2))

  SELECT CASE (astr)

  CASE ("1D")
    ans = 1

  CASE ("2D", "AX", "PL")
    ans = 2

  CASE DEFAULT
    ans = 3

  END SELECT
END FUNCTION GetNSDFromName

!----------------------------------------------------------------------------
!                                                    GetCoordinateSystemName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the name of a coordinate system from its integer ID
!
! This function converts an integer ID of [[CoordOpt_]] into a name.
! The name is a `String` object.
!
! The names are `"1D_H"`, `"1D_V"`, `"2D"`, `"AXISYM"`,
! `"PLANE_STRESS"`, `"PLANE_STRAIN"`, `"3D"`, `"CARTESTIAN"`,
! `"CYLINDRICAL"` and `"SPHERICAL"`.
! If `uid` is not a valid ID, the function returns `"CARTESTIAN"`.
!
! @warning
! The code spells the Cartesian name `"CARTESTIAN"`.
! [[GetCoordinateSystemID]] does not accept this spelling.
! @endwarning
!
! Returns:
!   ans : TYPE(String) - name of the coordinate system
!
! Examples
!
! - [test 1](|classes|CoordOpt/examples/GetCoordinateSystemName_test_1.F90)
!
! See also: [[GetCoordinateSystemID]]

FUNCTION GetCoordinateSystemName(uid) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: uid
  !! ID of the coordinate system
  TYPE(String) :: ans
  !! name of the coordinate system

  SELECT CASE (uid)
  CASE (TypeCoordOpt%oneD_H)
    ans = "1D_H"

  CASE (TypeCoordOpt%oneD_V)
    ans = "1D_V"

  CASE (TypeCoordOpt%twoD)
    ans = "2D"

  CASE (TypeCoordOpt%twoD_Axisym)
    ans = "AXISYM"

  CASE (TypeCoordOpt%planeStress)
    ans = "PLANE_STRESS"

  CASE (TypeCoordOpt%planeStrain)
    ans = "PLANE_STRAIN"

  CASE (TypeCoordOpt%threeD)
    ans = "3D"

  CASE (TypeCoordOpt%cartesian)
    ans = "CARTESTIAN"

  CASE (TypeCoordOpt%cylinderical)
    ans = "CYLINDRICAL"

  CASE (TypeCoordOpt%spherical)
    ans = "SPHERICAL"

  CASE DEFAULT
    ans = "CARTESTIAN"
  END SELECT
END FUNCTION GetCoordinateSystemName

!----------------------------------------------------------------------------
!                                                     GetCoordinateSystemID
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the integer ID of a coordinate system from its name
!
! This function converts a coordinate system name into its integer ID.
! The ID is one of the components of [[CoordOpt_]].
!
! The valid names are `"1D_H"`, `"1D_V"`, `"2D"`, `"AXISYM"`,
! `"PLANE_STRAIN"`, `"PLANE_STRESS"`, `"3D"`, `"CARTESIAN"`,
! `"CYLINDRICAL"` and `"SPHERICAL"`.
! If the name is not in this list, the function returns
! `TypeCoordOpt%default`, which is the ID of the Cartesian system.
!
! @note
! The comparison is case sensitive, so use upper case names.
! The function ignores trailing blanks.
! @endnote
!
! @warning
! [[GetCoordinateSystemName]] returns `"CARTESTIAN"` for the Cartesian
! system. That text is not a valid name here, so this function
! returns the default ID for it.
! @endwarning
!
! Returns:
!   ans : INTEGER(I4B) - ID of the coordinate system
!
! Examples
!
! - [test 1](|classes|CoordOpt/examples/GetCoordinateSystemID_test_1.F90)
!
! See also: [[GetCoordinateSystemName]]

FUNCTION GetCoordinateSystemID(name) RESULT(Ans)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the coordinate system
  INTEGER(I4B) :: ans
  !! ID of the coordinate system

  SELECT CASE (TRIM(name))
  CASE ("1D_H")
    ans = TypeCoordOpt%oneD_H

  CASE ("1D_V")
    ans = TypeCoordOpt%oneD_V

  CASE ("2D")
    ans = TypeCoordOpt%twoD

  CASE ("AXISYM")
    ans = TypeCoordOpt%twoD_Axisym

  CASE ("PLANE_STRAIN")
    ans = TypeCoordOpt%planeStrain

  CASE ("PLANE_STRESS")
    ans = TypeCoordOpt%planeStress

  CASE ("3D")
    ans = TypeCoordOpt%threeD

  CASE ("CARTESIAN")
    ans = TypeCoordOpt%cartesian

  CASE ("CYLINDRICAL")
    ans = TypeCoordOpt%cylinderical

  CASE ("SPHERICAL")
    ans = TypeCoordOpt%spherical

  CASE DEFAULT
    ans = TypeCoordOpt%default

  END SELECT
END FUNCTION GetCoordinateSystemID

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE CoordOpt_Class
