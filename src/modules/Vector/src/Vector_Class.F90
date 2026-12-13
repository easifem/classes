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
!

MODULE Vector_Class
USE GlobalData
USE BaseType
USE AbstractVector_Class
USE ExceptionHandler_Class, ONLY: e
USE FPL, ONLY: ParameterList_
IMPLICIT NONE
PRIVATE
CHARACTER(*), PARAMETER :: modName = "Vector_Class"
PUBLIC :: Vector_
PUBLIC :: VectorPointer_
PUBLIC :: vec_checkEssentialParam
PUBLIC :: DEALLOCATE
PUBLIC :: RealVector
PUBLIC :: RealVector_Pointer

!----------------------------------------------------------------------------
!                                                                 Vector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Native vector type
!
! `Vector_` stores a real vector of degrees of freedom (DOFs).
! It extends `AbstractVector_`, so `isInitiated` and `tSize` come from
! the parent type.
!
! The vector holds one block of real values and a DOF object.
! The DOF object records how the values map to nodes and to physical
! variables.
! Call `Initiate` with a parameter list before using the vector.
!
! The generic names `Set` and `Get` select the specific routines.
! `get5` is not part of the generic `Get`, so users cannot call it.

TYPE, EXTENDS(AbstractVector_) :: Vector_
  PRIVATE
  TYPE(RealVector_) :: RealVec
  !! the values of the vector
  TYPE(DOF_) :: dof
  !! the DOF layout of the values
CONTAINS
  PRIVATE
  PROCEDURE, PASS(obj) :: checkEssentialParam => vec_checkEssentialParam
  !! checks the essential keys of a parameter list
  PROCEDURE, PUBLIC, PASS(obj) :: initiate => vec_initiate
  !! initiates the vector from a parameter list
  PROCEDURE, PUBLIC, PASS(obj) :: Display => vec_Display
  !! displays the content of the vector
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => vec_Deallocate
  !! deallocates the data of the vector
  FINAL :: vec_Final
  !! finalizer, frees the data of the vector
  PROCEDURE, PASS(obj) :: set1 => vec_set1
  !! sets one entry
  PROCEDURE, PASS(obj) :: set2 => vec_set2
  !! sets all entries to one value
  PROCEDURE, PASS(obj) :: set3 => vec_set3
  !! sets all entries from an array
  PROCEDURE, PASS(obj) :: set4 => vec_set4
  !! sets the listed entries
  PROCEDURE, PASS(obj) :: set5 => vec_set5
  !! sets a range of entries to one value
  PROCEDURE, PASS(obj) :: set6 => vec_set6
  !! sets a range of entries from an array
  PROCEDURE, PASS(obj) :: set7 => vec_set7
  !! sets the values of the listed nodes

  PROCEDURE, PASS(obj) :: get1 => vec_get1
  !! returns one entry
  PROCEDURE, PASS(obj) :: get2 => vec_get2
  !! returns all entries
  PROCEDURE, PASS(obj) :: get3 => vec_get3
  !! returns the listed entries
  PROCEDURE, PASS(obj) :: get4 => vec_get4
  !! returns a range of entries
  PROCEDURE, PASS(obj) :: get5 => vec_get5
  !! unfinished stub, private and not in the generic `Get`

END TYPE Vector_

TYPE(Vector_), PARAMETER, PUBLIC :: TypeVector = Vector_()
!! an empty `Vector_` object, used as a default value

!----------------------------------------------------------------------------
!                                                             VectorPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a `Vector_` object.
!
! Use this type to build arrays of pointers to vectors.

TYPE :: VectorPointer_
  CLASS(Vector_), POINTER :: ptr => NULL()
  !! the pointer, null by default
END TYPE VectorPointer_


!----------------------------------------------------------------------------
!                                           checkEssentialParam@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Checks the essential keys of the parameter list.
!
! This routine checks that `param` holds what [[Vector_:Initiate]] needs.
! It raises an error when one of these checks fails.
!
! 1. `tNodes` is present and is a one-dimensional integer array.
! 2. `names` is present.
! 3. The number of names equals the size of `tNodes`.
! 4. Each name is a single character.
!
! The names are one string, separated by commas, such as `"U, V"`.
!
! Examples
!
! - [test 1](|classes|Vector/examples/CheckEssentialParam_test_1.F90)
!
! See also: [[Vector_:Initiate]]

INTERFACE
  MODULE SUBROUTINE vec_checkEssentialParam(obj, param)
    CLASS(Vector_), INTENT(IN) :: obj
    !! the vector object
    TYPE(ParameterList_), INTENT(IN) :: param
    !! parameter list to check
  END SUBROUTINE vec_checkEssentialParam
END INTERFACE


!----------------------------------------------------------------------------
!                                                      Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Initiates a `Vector_` object from a parameter list.
!
! This routine allocates the vector and sets all its values to zero.
! The parameter list `param` describes the layout of the vector.
! The routine first calls `checkEssentialParam` on `param`.
!
! The essential keys of `param` are:
!
! - `tNodes`: a one-dimensional integer array.
!   Entry `i` is the number of nodes of physical variable `i`.
! - `names`: one string with the name of each physical variable.
!   A name is a single character.
!   Separate the names by commas, for example `"U, V, P"`.
!   The number of names must equal the size of `tNodes`.
!
! The optional keys of `param` are:
!
! - `spaceCompo`: integer array with the number of space components of
!   each variable. The default is 1 for each variable.
! - `timeCompo`: integer array with the number of time components of
!   each variable. The default is 1 for each variable.
! - `storageFMT`: the storage format of the values.
!   The default is `FMT_DOF`.
!
! After the call, `obj%isInitiated` is true.
! The component `obj%tSize` holds the total number of values.
!
! Examples
!
! - [test 1](|classes|Vector/examples/Initiate_test_1.F90)
!
! See also: [[Vector_:Deallocate]], [[Vector_:checkEssentialParam]]

INTERFACE
  MODULE SUBROUTINE vec_Initiate(obj, param)
    CLASS(Vector_), INTENT(INOUT) :: obj
    !! the vector to initiate
    TYPE(ParameterList_), INTENT(IN) :: param
    !! parameters, see the description for the keys
  END SUBROUTINE vec_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Deallocate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Deallocates the data of a `Vector_` object.
!
! This routine frees the values and the DOF data of `obj`.
! It sets `obj%tSize` to 0 and `obj%isInitiated` to false.
!
! Examples
!
! - [test 1](|classes|Vector/examples/Deallocate_test_1.F90)
!
! See also: [[Vector_:Initiate]]

INTERFACE DEALLOCATE
  MODULE SUBROUTINE vec_Deallocate(obj)
    CLASS(Vector_), INTENT(INOUT) :: obj
    !! the vector to deallocate
  END SUBROUTINE vec_Deallocate
END INTERFACE DEALLOCATE


!----------------------------------------------------------------------------
!                                                         Final@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `Vector_`.
!
! The compiler calls this routine when a `Vector_` object goes out of
! scope. It frees the data of `obj`, as `Deallocate` does.
!
! See also: [[Vector_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE vec_Final(obj)
    TYPE(Vector_), INTENT(INOUT) :: obj
    !! the vector to finalize
  END SUBROUTINE vec_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Vector@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Returns an initiated `Vector_` object.
!
! This function builds a vector from `param`.
! The keys of `param` are the same as in [[Vector_:Initiate]].
!
! Returns:
!   ans : `TYPE(Vector_)` - the initiated vector
!
! Examples
!
! - [test 1](|classes|Vector/examples/RealVector_test_1.F90)
!
! See also: [[Vector_:Initiate]]

INTERFACE RealVector
  MODULE FUNCTION vec_Constructor1(param) RESULT(Ans)
    TYPE(ParameterList_), INTENT(IN) :: param
    !! parameters, see [[Vector_:Initiate]]
    TYPE(Vector_) :: ans
    !! the initiated vector
  END FUNCTION vec_Constructor1
END INTERFACE RealVector

!----------------------------------------------------------------------------
!                                                 Vector_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Returns a pointer to a new initiated `Vector_` object.
!
! This function allocates a new vector and initiates it from `param`.
! The keys of `param` are the same as in [[Vector_:Initiate]].
!
! @note
! The caller owns the pointer. Deallocate it when it is no longer needed.
! @endnote
!
! Returns:
!   ans : `CLASS(Vector_), POINTER` - the new initiated vector
!
! Examples
!
! - [test 1](|classes|Vector/examples/RealVector_test_1.F90)
!
! See also: [[Vector_:Initiate]]

INTERFACE RealVector_Pointer
  MODULE FUNCTION vec_Constructor_1(param) RESULT(Ans)
    TYPE(ParameterList_), INTENT(IN) :: param
    !! parameters, see [[Vector_:Initiate]]
    CLASS(Vector_), POINTER :: ans
    !! pointer to the new initiated vector
  END FUNCTION vec_Constructor_1
END INTERFACE RealVector_Pointer

!----------------------------------------------------------------------------
!                                                                 Display@IO
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Displays the content of a `Vector_` object.
!
! This routine writes the following, in this order.
!
! 1. The message `msg`, if it is not empty.
! 2. The line `isInitiated : TRUE` or `isInitiated : FALSE`.
! 3. The total size `tSize`.
! 4. The values.
! 5. The DOF data.
!
! Items 1 and 2 go to the unit `unitNo`.
! If `unitNo` is absent, they go to standard output.
!
! @note
! Items 3 to 5 always go to standard output, even when `unitNo` is
! present.
! @endnote
!
! Examples
!
! - [test 1](|classes|Vector/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE vec_Display(obj, msg, unitNo)
    CLASS(Vector_), INTENT(INOUT) :: obj
    !! the vector to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message written before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit for the message and the `isInitiated` line; default is
    !! standard output
  END SUBROUTINE vec_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Sets a single entry of the vector.
!
! This routine sets entry `nodenum` of `obj` to `VALUE`.
!
! In debug builds, the routine raises an error if `obj` is not
! initiated or if `nodenum` is larger than `obj%tSize`.
!
! Examples
!
! - [test 1](|classes|Vector/examples/Set_test_1.F90)

INTERFACE
  MODULE SUBROUTINE vec_set1(obj, nodenum, VALUE)
    CLASS(Vector_), INTENT(INOUT) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! index of the entry, from 1 to `obj%tSize`
    REAL(DFP), INTENT(IN) :: VALUE
    !! new value of the entry
  END SUBROUTINE vec_set1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Sets all entries of the vector to one value.
!
! This routine sets every entry of `obj` to `VALUE`.
!
! In debug builds, the routine raises an error if `obj` is not
! initiated.
!
! Examples
!
! - [test 1](|classes|Vector/examples/Set_test_1.F90)

INTERFACE
  MODULE SUBROUTINE vec_set2(obj, VALUE)
    CLASS(Vector_), INTENT(INOUT) :: obj
    !! the vector
    REAL(DFP), INTENT(IN) :: VALUE
    !! value given to every entry
  END SUBROUTINE vec_set2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Sets all entries of the vector from an array.
!
! This routine copies `VALUE` into `obj`.
!
! In debug builds, the routine raises an error if `obj` is not
! initiated. It also raises an error if `SIZE(VALUE)` differs from
! `obj%tSize`.
!
! Examples
!
! - [test 1](|classes|Vector/examples/Set_test_1.F90)

INTERFACE
  MODULE SUBROUTINE vec_set3(obj, VALUE)
    CLASS(Vector_), INTENT(INOUT) :: obj
    !! the vector
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values, `SIZE(VALUE)` must equal `obj%tSize`
  END SUBROUTINE vec_set3
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Sets the listed entries of the vector.
!
! This routine sets entry `nodenum(i)` of `obj` to `VALUE(i)`.
! The numbers in `nodenum` are entry indices, not node numbers.
!
! In debug builds, the routine raises an error if `obj` is not
! initiated or if any `nodenum(i)` is larger than `obj%tSize`.
!
! Examples
!
! - [test 2](|classes|Vector/examples/Set_test_2.F90)
!
! See also: [[Vector_:set7]]

INTERFACE
  MODULE SUBROUTINE vec_set4(obj, nodenum, VALUE)
    CLASS(Vector_), INTENT(INOUT) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! entry indices, each from 1 to `obj%tSize`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values, `SIZE(VALUE)` must equal `SIZE(nodenum)`
  END SUBROUTINE vec_set4
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Sets a range of entries to one value.
!
! This routine sets the entries `istart`, `istart + stride`, ... up to
! `iend` of `obj` to `VALUE`.
!
! In debug builds, the routine raises an error if `obj` is not
! initiated or if `istart` or `iend` is larger than `obj%tSize`.
!
! Examples
!
! - [test 2](|classes|Vector/examples/Set_test_2.F90)
!
! See also: [[Vector_:set6]]

INTERFACE
  MODULE SUBROUTINE vec_set5(obj, iStart, iEnd, stride, VALUE)
    CLASS(Vector_), INTENT(INOUT) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN) :: istart
    !! first entry, from 1 to `obj%tSize`
    INTEGER(I4B), INTENT(IN) :: iend
    !! last entry, from 1 to `obj%tSize`
    INTEGER(I4B), INTENT(IN) :: stride
    !! step between two entries
    REAL(DFP), INTENT(IN) :: VALUE
    !! value given to each selected entry
  END SUBROUTINE vec_set5
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Sets a range of entries from an array.
!
! This routine copies `VALUE` into the entries `istart`,
! `istart + stride`, ... up to `iend` of `obj`.
! The number of selected entries is `(iend - istart + stride) / stride`.
!
! In debug builds, the routine raises an error if `obj` is not
! initiated or if the range is out of bounds.
!
! Examples
!
! - [test 2](|classes|Vector/examples/Set_test_2.F90)
!
! See also: [[Vector_:set5]]

INTERFACE
  MODULE SUBROUTINE vec_set6(obj, istart, iend, stride, VALUE)
    CLASS(Vector_), INTENT(INOUT) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN) :: istart
    !! first entry, from 1 to `obj%tSize`
    INTEGER(I4B), INTENT(IN) :: iend
    !! last entry, from 1 to `obj%tSize`
    INTEGER(I4B), INTENT(IN) :: stride
    !! step between two entries
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values, one for each selected entry
  END SUBROUTINE vec_set6
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Sets the values of the listed nodes, per degree of freedom.
!
! This routine sets the values of the degrees of freedom (DOFs) at the
! nodes in `nodeNum`.
! The entries of `nodeNum` are node numbers, not entry indices as in
! [[Vector_:set4]].
!
! If `dofs` is present, the routine sets the DOFs in `dofs`.
! Otherwise it sets all DOFs of the vector.
! Let `n` be the number of DOFs set and `m` be `SIZE(nodeNum)`.
! Then `VALUE` holds `n * m` values.
!
! The argument `storageFMT` gives the order of `VALUE`.
!
! - `FMT_DOF`: all nodes of the first DOF, then all nodes of the next
!   DOF, and so on.
! - `FMT_NODES`: all DOFs of the first node, then all DOFs of the next
!   node, and so on.
!
! If `dofs` is absent, the routine converts `VALUE` when `storageFMT`
! differs from the storage format of the vector.
!
! In debug builds, the routine raises an error if `obj` is not
! initiated, if `storageFMT` is not `FMT_DOF` or `FMT_NODES`, or if
! `SIZE(VALUE)` is not `n * m`.
!
! Examples
!
! - [test 3](|classes|Vector/examples/Set_test_3.F90)
!
! See also: [[Vector_:set4]]

INTERFACE
  MODULE SUBROUTINE vec_set7(obj, nodeNum, VALUE, storageFMT, dofs)
    CLASS(Vector_), INTENT(INOUT) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN) :: nodeNum(:)
    !! node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values, ordered as given by `storageFMT`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! order of `VALUE`, either `FMT_DOF` or `FMT_NODES`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dofs(:)
    !! DOFs to set; default is all DOFs of the vector
  END SUBROUTINE vec_set7
END INTERFACE

!----------------------------------------------------------------------------
!                                                            get@getMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Returns one entry of the vector.
!
! This function returns entry `nodenum` of `obj`.
!
! @warning
! In all builds, the function checks `obj%isInitiated` and that
! `nodenum` is at most `obj%tSize`. If a check fails, it prints an
! information message and does not stop. It then reads the entry anyway.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - the value of the entry
!
! Examples
!
! - [test 1](|classes|Vector/examples/Get_test_1.F90)

INTERFACE
  MODULE FUNCTION vec_get1(obj, nodenum) RESULT(ans)
    CLASS(Vector_), INTENT(IN) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! entry index, from 1 to `obj%tSize`
    REAL(DFP) :: ans
    !! the value of the entry
  END FUNCTION vec_get1
END INTERFACE

!----------------------------------------------------------------------------
!                                                            get@getMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Returns all entries of the vector.
!
! This function returns a copy of all values of `obj`.
! If `obj` is not initiated, it prints an information message.
!
! Returns:
!   ans : REAL(DFP), ALLOCATABLE(:) - all values, of size `obj%tSize`
!
! Examples
!
! - [test 1](|classes|Vector/examples/Get_test_1.F90)

INTERFACE
  MODULE FUNCTION vec_get2(obj) RESULT(ans)
    CLASS(Vector_), INTENT(IN) :: obj
    !! the vector
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! all values of the vector
  END FUNCTION vec_get2
END INTERFACE

!----------------------------------------------------------------------------
!                                                            get@getMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Returns the listed entries of the vector.
!
! This function returns entry `nodenum(i)` of `obj` as `ans(i)`.
!
! @warning
! In all builds, the function checks `obj%isInitiated` and that no
! `nodenum(i)` is larger than `obj%tSize`. If a check fails, it prints
! an information message and does not stop. It then reads the entries
! anyway.
! @endwarning
!
! Returns:
!   ans : REAL(DFP)(SIZE(nodenum)) - the values of the listed entries
!
! Examples
!
! - [test 1](|classes|Vector/examples/Get_test_1.F90)

INTERFACE
  MODULE FUNCTION vec_get3(obj, nodenum) RESULT(ans)
    CLASS(Vector_), INTENT(IN) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! entry indices, each from 1 to `obj%tSize`
    REAL(DFP) :: ans(SIZE(nodenum))
    !! the values of the listed entries
  END FUNCTION vec_get3
END INTERFACE

!----------------------------------------------------------------------------
!                                                            get@getMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Returns a range of entries of the vector.
!
! This function returns the entries `istart`, `istart + stride`, ...
! up to `iend` of `obj`.
!
! @warning
! In all builds, the function checks `obj%isInitiated` and that
! `istart` and `iend` are at most `obj%tSize`. If a check fails, it
! prints an information message and does not stop. It then reads the
! entries anyway.
! @endwarning
!
! Returns:
!   ans : REAL(DFP), ALLOCATABLE(:) - the values of the selected entries
!
! Examples
!
! - [test 1](|classes|Vector/examples/Get_test_1.F90)

INTERFACE
  MODULE FUNCTION vec_get4(obj, istart, iend, stride) RESULT(ans)
    CLASS(Vector_), INTENT(IN) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN) :: istart
    !! first entry, from 1 to `obj%tSize`
    INTEGER(I4B), INTENT(IN) :: iend
    !! last entry, from 1 to `obj%tSize`
    INTEGER(I4B), INTENT(IN) :: stride
    !! step between two entries
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! the values of the selected entries
  END FUNCTION vec_get4
END INTERFACE

!----------------------------------------------------------------------------
!                                                            get@getMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Unfinished stub to get the values of the listed nodes.
!
! This function is not implemented. It does not set `ans`; it prints
! an information message.
!
! @warning
! The binding `get5` is private and not part of the generic `Get`.
! Users cannot call this function.
! @endwarning

INTERFACE
  MODULE FUNCTION vec_get5(obj, nodeNum, storageFMT, dofs) RESULT(ans)
    CLASS(Vector_), INTENT(IN) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN) :: nodeNum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! order of the result, `FMT_DOF` or `FMT_NODES`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dofs(:)
    !! DOFs to get; default is all DOFs of the vector
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! not set by the current code
  END FUNCTION vec_get5
END INTERFACE

END MODULE Vector_Class
