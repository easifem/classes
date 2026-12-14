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

!----------------------------------------------------------------------------
!                                                       Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Copy one [[Polynomial3D_]] into another.
!
! Copies the terms and the variable names of `obj2` into `obj`.
! This is the specific procedure behind `obj = obj2`.
!
! The routine copies the degrees, the coefficients and the internal
! data `x` when `obj2` holds them, and skips them otherwise.
!
! @bug
! Assigning an empty polynomial to an initiated one leaves the old
! terms in `obj`. The routine skips the empty parts of `obj2`.
! @endbug
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Assign_test_1.F90)
!   copy of a polynomial, its coefficients and names
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjObj( obj, obj2 )
  CLASS( Polynomial3D_ ), INTENT( INOUT ) :: obj
  !! the polynomial to set
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial to copy
END SUBROUTINE func_AssignObjObj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Set a [[Polynomial3D_]] from a [[Monomial3D_]].
!
! Turns `obj2` into a polynomial with one term.
! The coefficient is 1.
! The degrees and the variable names are those of `obj2`.
! This is the specific procedure behind `obj = obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Assign_test_1.F90)
!   assignment of a monomial
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjMono( obj, obj2 )
  CLASS( Polynomial3D_ ), INTENT( INOUT ) :: obj
  !! the polynomial to set
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial to copy
END SUBROUTINE func_AssignObjMono
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Set a [[Polynomial3D_]] from an `Int8` integer.
!
! Turns `obj2` into a constant polynomial with one term.
! The term has degree 0 in each variable.
! The coefficient is `obj2` converted to a real number.
! The variable names are `"x"`, `"y"` and `"z"`.
! This is the specific procedure behind `obj = obj2`.
!
! See also: [[func_AssignObjInt32]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjInt8( obj, obj2 )
  CLASS( Polynomial3D_ ), INTENT( INOUT ) :: obj
  !! the polynomial to set
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the constant value
END SUBROUTINE func_AssignObjInt8
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Set a [[Polynomial3D_]] from an `Int16` integer.
!
! Turns `obj2` into a constant polynomial with one term.
! The term has degree 0 in each variable.
! The coefficient is `obj2` converted to a real number.
! The variable names are `"x"`, `"y"` and `"z"`.
! This is the specific procedure behind `obj = obj2`.
!
! See also: [[func_AssignObjInt32]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjInt16( obj, obj2 )
  CLASS( Polynomial3D_ ), INTENT( INOUT ) :: obj
  !! the polynomial to set
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the constant value
END SUBROUTINE func_AssignObjInt16
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Set a [[Polynomial3D_]] from an `Int32` integer.
!
! Turns `obj2` into a constant polynomial with one term.
! The term has degree 0 in each variable.
! The coefficient is `obj2` converted to a real number.
! The variable names are `"x"`, `"y"` and `"z"`.
! This is the specific procedure behind `obj = obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Assign_test_1.F90)
!   assignment of an integer
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjInt32( obj, obj2 )
  CLASS( Polynomial3D_ ), INTENT( INOUT ) :: obj
  !! the polynomial to set
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the constant value
END SUBROUTINE func_AssignObjInt32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Set a [[Polynomial3D_]] from an `Int64` integer.
!
! Turns `obj2` into a constant polynomial with one term.
! The term has degree 0 in each variable.
! The coefficient is `obj2` converted to a real number.
! The variable names are `"x"`, `"y"` and `"z"`.
! This is the specific procedure behind `obj = obj2`.
!
! See also: [[func_AssignObjInt32]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjInt64( obj, obj2 )
  CLASS( Polynomial3D_ ), INTENT( INOUT ) :: obj
  !! the polynomial to set
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the constant value
END SUBROUTINE func_AssignObjInt64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Set a [[Polynomial3D_]] from a `Real32` number.
!
! Turns `obj2` into a constant polynomial with one term.
! The term has degree 0 in each variable.
! The coefficient is `obj2` converted to the default real kind.
! The variable names are `"x"`, `"y"` and `"z"`.
! This is the specific procedure behind `obj = obj2`.
!
! See also: [[func_AssignObjReal64]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjReal32( obj, obj2 )
  CLASS( Polynomial3D_ ), INTENT( INOUT ) :: obj
  !! the polynomial to set
  REAL( Real32), INTENT( IN ) :: obj2
  !! the constant value
END SUBROUTINE func_AssignObjReal32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Set a [[Polynomial3D_]] from a `Real64` number.
!
! Turns `obj2` into a constant polynomial with one term.
! The term has degree 0 in each variable.
! The coefficient is `obj2` converted to the default real kind.
! The variable names are `"x"`, `"y"` and `"z"`.
! This is the specific procedure behind `obj = obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Assign_test_1.F90)
!   assignment of a real number
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjReal64( obj, obj2 )
  CLASS( Polynomial3D_ ), INTENT( INOUT ) :: obj
  !! the polynomial to set
  REAL( Real64), INTENT( IN ) :: obj2
  !! the constant value
END SUBROUTINE func_AssignObjReal64
END INTERFACE
