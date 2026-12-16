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
! summary: Copy one [[Polynomial2D_]] into another
!
! Copies the degrees, coefficients, variable names and monomials of
! `obj2` into `obj`. This is the `obj = obj2` assignment.
!
! If `obj2` holds no terms, `obj` also holds no terms after the call.
!
! Changes:
!   - 2026-12-16: An empty `obj2` empties `obj`
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Assign_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjObj( obj, obj2 )
  CLASS( Polynomial2D_ ), INTENT( INOUT ) :: obj
  !! the polynomial that receives the copy
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial to copy
END SUBROUTINE func_AssignObjObj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Set a [[Polynomial2D_]] from a [[Monomial2D_]]
!
! Makes `obj` a polynomial with one term. The term has coefficient 1.
! Its powers and variable names come from `obj2`. This is the
! `obj = obj2` assignment.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Assign_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjMono( obj, obj2 )
  CLASS( Polynomial2D_ ), INTENT( INOUT ) :: obj
  !! the polynomial to set
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial to copy
END SUBROUTINE func_AssignObjMono
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Set a [[Polynomial2D_]] to a constant from an `Int8` integer
!
! Makes `obj` a constant polynomial with one term of degree 0 in both
! variables. The variable names are `"x"` and `"y"`. This is the
! `obj = obj2` assignment.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Assign_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjInt8( obj, obj2 )
  CLASS( Polynomial2D_ ), INTENT( INOUT ) :: obj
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
! summary: Set a [[Polynomial2D_]] to a constant from an `Int16` integer
!
! Makes `obj` a constant polynomial with one term of degree 0 in both
! variables. The variable names are `"x"` and `"y"`. This is the
! `obj = obj2` assignment.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Assign_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjInt16( obj, obj2 )
  CLASS( Polynomial2D_ ), INTENT( INOUT ) :: obj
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
! summary: Set a [[Polynomial2D_]] to a constant from an `Int32` integer
!
! Makes `obj` a constant polynomial with one term of degree 0 in both
! variables. The variable names are `"x"` and `"y"`. This is the
! `obj = obj2` assignment.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Assign_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjInt32( obj, obj2 )
  CLASS( Polynomial2D_ ), INTENT( INOUT ) :: obj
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
! summary: Set a [[Polynomial2D_]] to a constant from an `Int64` integer
!
! Makes `obj` a constant polynomial with one term of degree 0 in both
! variables. The variable names are `"x"` and `"y"`. This is the
! `obj = obj2` assignment.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Assign_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjInt64( obj, obj2 )
  CLASS( Polynomial2D_ ), INTENT( INOUT ) :: obj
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
! summary: Set a [[Polynomial2D_]] to a constant from a `Real32` number
!
! Makes `obj` a constant polynomial with one term of degree 0 in both
! variables. The variable names are `"x"` and `"y"`. This is the
! `obj = obj2` assignment.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Assign_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjReal32( obj, obj2 )
  CLASS( Polynomial2D_ ), INTENT( INOUT ) :: obj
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
! summary: Set a [[Polynomial2D_]] to a constant from a `Real64` number
!
! Makes `obj` a constant polynomial with one term of degree 0 in both
! variables. The variable names are `"x"` and `"y"`. This is the
! `obj = obj2` assignment.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Assign_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjReal64( obj, obj2 )
  CLASS( Polynomial2D_ ), INTENT( INOUT ) :: obj
  !! the polynomial to set
  REAL( Real64), INTENT( IN ) :: obj2
  !! the constant value
END SUBROUTINE func_AssignObjReal64
END INTERFACE
