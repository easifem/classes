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

MODULE AbstractVector_Class
USE GlobalData
USE BaseType
USE ExceptionHandler_Class, ONLY: e
USE FPL, ONLY: ParameterList_
IMPLICIT NONE
PRIVATE
CHARACTER(LEN=*), PARAMETER :: modName = "AbstractVector_Class"

!----------------------------------------------------------------------------
!                                                           AbstractVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Abstract parent class of vectors
!
! This class defines the interface that every vector type must provide.
! It holds the size; child classes store the values.
! The class defines the deferred procedures `Initiate`, `Deallocate` and
! `Display`.
! It also defines the generic `Set` and `Get`, which write and read
! entries of the vector.

TYPE, ABSTRACT :: AbstractVector_
  LOGICAL(LGT) :: isInitiated = .FALSE.
  !! true after a call to Initiate
  INTEGER(I4B) :: tSize = 0
  !! total number of entries of the vector
CONTAINS
  PRIVATE
  PROCEDURE(aVec_Initiate), DEFERRED, PUBLIC, PASS(obj) :: initiate
  !! initiates the vector from a parameter list
  PROCEDURE(aVec_Deallocate), DEFERRED, PUBLIC, PASS(obj) :: Deallocate
  !! releases the data of the vector
  PROCEDURE(aVec_Display), DEFERRED, PUBLIC, PASS(obj) :: Display
  !! displays the vector with a message
  PROCEDURE(aVec_set1), DEFERRED, PASS(obj) :: set1
  !! sets one entry
  PROCEDURE(aVec_set2), DEFERRED, PASS(obj) :: set2
  !! sets all entries to one value
  PROCEDURE(aVec_set3), DEFERRED, PASS(obj) :: set3
  !! sets all entries from an array
  PROCEDURE(aVec_set4), DEFERRED, PASS(obj) :: set4
  !! sets several entries from an array
  PROCEDURE(aVec_set5), DEFERRED, PASS(obj) :: set5
  !! sets a strided range to one value
  PROCEDURE(aVec_set6), DEFERRED, PASS(obj) :: set6
  !! sets a strided range from an array
  PROCEDURE(aVec_set7), DEFERRED, PASS(obj) :: set7
  !! sets entries at nodes using a storage format
  GENERIC, PUBLIC :: set => set1, set2, set3, &
    & set4, set5, set6, set7
  !! generic name of all `set` procedures

  PROCEDURE(aVec_get1), DEFERRED, PASS(obj) :: get1
  !! returns one entry
  PROCEDURE(aVec_get2), DEFERRED, PASS(obj) :: get2
  !! returns all entries
  PROCEDURE(aVec_get3), DEFERRED, PASS(obj) :: get3
  !! returns several entries
  PROCEDURE(aVec_get4), DEFERRED, PASS(obj) :: get4
  !! returns a strided range of entries
  GENERIC, PUBLIC :: get => get1, get2, &
    & get3, get4
  !! generic name of all `get` procedures
END TYPE AbstractVector_

PUBLIC :: AbstractVector_

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiates the vector from a parameter list
!
! This deferred procedure initiates the vector from the options in `param`.
! Each child class decides which options it reads.

ABSTRACT INTERFACE
  SUBROUTINE aVec_Initiate(obj, param)
    IMPORT :: AbstractVector_, ParameterList_
    CLASS(AbstractVector_), INTENT(INOUT) :: obj
    !! the vector to initiate
    TYPE(ParameterList_), INTENT(IN) :: param
    !! options used to build the vector
  END SUBROUTINE aVec_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Displays the vector with a message
!
! This deferred procedure prints the message `msg` and then the vector.
! Each child class decides the output format.

ABSTRACT INTERFACE
  SUBROUTINE aVec_Display(obj, msg, unitNo)
    IMPORT :: AbstractVector_, I4B
    CLASS(AbstractVector_), INTENT(INOUT) :: obj
    !! the vector to display
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message printed before the vector
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file
  END SUBROUTINE aVec_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Releases the data held by the vector
!
! This deferred procedure frees the memory of the vector.
! Each child class decides what it releases.

ABSTRACT INTERFACE
  SUBROUTINE aVec_Deallocate(obj)
    IMPORT :: AbstractVector_
    CLASS(AbstractVector_), INTENT(INOUT) :: obj
    !! the vector to deallocate
  END SUBROUTINE aVec_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets one entry of the vector
!
! This deferred procedure sets the entry at `nodenum` to `value`.
! It is one of the specific procedures of the generic `Set`.

ABSTRACT INTERFACE
  SUBROUTINE aVec_set1(obj, nodenum, value)
    IMPORT :: AbstractVector_, I4B, DFP
    CLASS(AbstractVector_), INTENT(INOUT) :: obj
    !! the vector to change
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! position of the entry
    REAL(DFP), INTENT(IN) :: value
    !! new value of the entry
  END SUBROUTINE aVec_set1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets all entries of the vector to one value
!
! This deferred procedure sets every entry of the vector to `value`.
! It is one of the specific procedures of the generic `Set`.

ABSTRACT INTERFACE
  SUBROUTINE aVec_set2(obj, value)
    IMPORT :: AbstractVector_, DFP
    CLASS(AbstractVector_), INTENT(INOUT) :: obj
    !! the vector to change
    REAL(DFP), INTENT(IN) :: value
    !! new value of every entry
  END SUBROUTINE aVec_set2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets all entries of the vector from an array
!
! This deferred procedure copies the array `value` into the vector.
! It is one of the specific procedures of the generic `Set`.

ABSTRACT INTERFACE
  SUBROUTINE aVec_set3(obj, value)
    IMPORT :: AbstractVector_, DFP
    CLASS(AbstractVector_), INTENT(INOUT) :: obj
    !! the vector to change
    REAL(DFP), INTENT(IN) :: value(:)
    !! new values of the entries
  END SUBROUTINE aVec_set3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets several entries of the vector from an array
!
! This deferred procedure sets the entry at `nodenum(i)` to `value(i)`.
! It is one of the specific procedures of the generic `Set`.
!
! @note
! `value` must have the same size as `nodenum`.
! @endnote

ABSTRACT INTERFACE
  SUBROUTINE aVec_set4(obj, nodenum, value)
    IMPORT :: AbstractVector_, I4B, DFP
    CLASS(AbstractVector_), INTENT(INOUT) :: obj
    !! the vector to change
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! positions of the entries
    REAL(DFP), INTENT(IN) :: value(:)
    !! new values, `SIZE(value) = SIZE(nodenum)`
  END SUBROUTINE aVec_set4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets a strided range of entries to one value
!
! This deferred procedure sets the entries `istart`, `istart + stride`,
! and so on up to `iend` to `value`.
! Positions start at 1, and the range includes `iend`.
! It is one of the specific procedures of the generic `Set`.

ABSTRACT INTERFACE
  SUBROUTINE aVec_set5(obj, iStart, iEnd, stride, value)
    IMPORT :: AbstractVector_, I4B, DFP
    CLASS(AbstractVector_), INTENT(INOUT) :: obj
    !! the vector to change
    INTEGER(I4B), INTENT(IN) :: istart
    !! first position of the range
    INTEGER(I4B), INTENT(IN) :: iend
    !! last position of the range
    INTEGER(I4B), INTENT(IN) :: stride
    !! step between two positions of the range
    REAL(DFP), INTENT(IN) :: value
    !! new value of every entry in the range
  END SUBROUTINE aVec_set5
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets a strided range of entries from an array
!
! This deferred procedure sets the entries `istart`, `istart + stride`,
! and so on up to `iend` to the values in `value`.
! Positions start at 1, and the range includes `iend`.
! It is one of the specific procedures of the generic `Set`.
!
! @note
! `value` must hold one value for each entry of the range.
! @endnote

ABSTRACT INTERFACE
  SUBROUTINE aVec_set6(obj, istart, iend, stride, value)
    IMPORT :: AbstractVector_, I4B, DFP
    CLASS(AbstractVector_), INTENT(INOUT) :: obj
    !! the vector to change
    INTEGER(I4B), INTENT(IN) :: istart
    !! first position of the range
    INTEGER(I4B), INTENT(IN) :: iend
    !! last position of the range
    INTEGER(I4B), INTENT(IN) :: stride
    !! step between two positions of the range
    REAL(DFP), INTENT(IN) :: value(:)
    !! new values, one for each entry in the range
  END SUBROUTINE aVec_set6
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets entries at given nodes using a storage format
!
! This deferred procedure sets the entries of the nodes in `nodeNum`
! from `value`.
! The argument `storageFMT` sets the order of `value`.
! Use `FMT_DOF` or `FMT_NODES` from `GlobalData`.
! If `dofs` is present, it sets the degrees of freedom in `dofs`.
! Otherwise it sets every degree of freedom.
! It is one of the specific procedures of the generic `Set`.

ABSTRACT INTERFACE
  SUBROUTINE aVec_set7(obj, nodeNum, value, storageFMT, dofs)
    IMPORT :: AbstractVector_, I4B, DFP
    CLASS(AbstractVector_), INTENT(INOUT) :: obj
    !! the vector to change
    INTEGER(I4B), INTENT(IN) :: nodeNum(:)
    !! node numbers
    REAL(DFP), INTENT(IN) :: value(:)
    !! new values
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `value`, `FMT_DOF` or `FMT_NODES`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dofs(:)
    !! degrees of freedom to set; default is all of them
  END SUBROUTINE aVec_set7
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns one entry of the vector
!
! This function returns the entry at position `nodenum`.
! It is one of the specific procedures of the generic `Get`.

INTERFACE
  FUNCTION aVec_get1(obj, nodenum) RESULT(ans)
    IMPORT :: AbstractVector_, I4B, DFP
    CLASS(AbstractVector_), INTENT(IN) :: obj
    !! the vector to read
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! position of the entry
    REAL(DFP) :: ans
    !! value of the entry
  END FUNCTION aVec_get1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns all entries of the vector
!
! This function returns a copy of all entries of the vector.
! It is one of the specific procedures of the generic `Get`.

INTERFACE
  FUNCTION aVec_get2(obj) RESULT(ans)
    IMPORT :: AbstractVector_, DFP
    CLASS(AbstractVector_), INTENT(IN) :: obj
    !! the vector to read
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! values of all entries
  END FUNCTION aVec_get2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns several entries of the vector
!
! This function returns the entries at the positions in `nodenum`.
! Entry `i` of the result is the entry at `nodenum(i)`.
! It is one of the specific procedures of the generic `Get`.

INTERFACE
  FUNCTION aVec_get3(obj, nodenum) RESULT(ans)
    IMPORT :: AbstractVector_, DFP, I4B
    CLASS(AbstractVector_), INTENT(IN) :: obj
    !! the vector to read
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! positions of the entries
    REAL(DFP) :: ans(SIZE(nodenum))
    !! values of the entries, `SIZE(ans) = SIZE(nodenum)`
  END FUNCTION aVec_get3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a strided range of entries of the vector
!
! This function returns the entries `istart`, `istart + stride`, and so
! on up to `iend`.
! It is one of the specific procedures of the generic `Get`.

INTERFACE
  FUNCTION aVec_get4(obj, istart, iend, stride) RESULT(ans)
    IMPORT :: AbstractVector_, DFP, I4B
    CLASS(AbstractVector_), INTENT(IN) :: obj
    !! the vector to read
    INTEGER(I4B), INTENT(IN) :: istart
    !! first position of the range
    INTEGER(I4B), INTENT(IN) :: iend
    !! last position of the range
    INTEGER(I4B), INTENT(IN) :: stride
    !! step between two positions of the range
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! values of the entries in the range
  END FUNCTION aVec_get4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns entries at given nodes using a storage format
!
! This function returns the entries of the nodes in `nodeNum`.
! The argument `storageFMT` sets the order of the result.
! Use `FMT_DOF` or `FMT_NODES` from `GlobalData`.
! If `dofs` is present, the result holds the degrees of freedom in
! `dofs`.
! Otherwise it holds every degree of freedom.
!
! @note
! This procedure is not bound to `AbstractVector_`, so the generic `Get`
! does not include it.
! @endnote

ABSTRACT INTERFACE
  FUNCTION aVec_get5(obj, nodeNum, storageFMT, dofs) RESULT(ans)
    IMPORT :: AbstractVector_, I4B, DFP
    CLASS(AbstractVector_), INTENT(IN) :: obj
    !! the vector to read
    INTEGER(I4B), INTENT(IN) :: nodeNum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of the result, `FMT_DOF` or `FMT_NODES`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dofs(:)
    !! degrees of freedom to return; default is all of them
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! requested values
  END FUNCTION aVec_get5
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractVector_Class
