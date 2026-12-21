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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Coefficient of an element at its quadrature points
!
! Include this file after CONTAINS in the submodules that assemble a
! matrix with a scalar coefficient, such as a density or a Lame parameter.
!
! `meshField` can be constant, or defined at the quadrature points or at
! the nodes. `ans` always holds one value per quadrature point.
!
! The values of a nodal field are interpolated. If their number is the
! number of nodes of the geometry, the routine uses the shape functions of
! the geometry. Otherwise it uses those of the element.
!
! use statement:
! USE BaseType, ONLY: ElemshapeData_
! USE BaseType, ONLY: FEVariable_
! USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
! USE BaseType, ONLY: math => TypeMathOpt
! USE ElemshapeData_Method, ONLY: GetInterpolation_

SUBROUTINE GetCoefficient(meshField, iel, elemsd, geoelemsd, fevar, ans)
  CLASS(MeshField_), INTENT(IN) :: meshField
  !! scalar mesh field
  INTEGER(I4B), INTENT(IN) :: iel
  !! local element number
  TYPE(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape functions of the element at the quadrature points
  TYPE(ElemshapeData_), INTENT(IN) :: geoelemsd
  !! shape functions of the geometry at the quadrature points
  TYPE(FEVariable_), INTENT(INOUT) :: fevar
  !! work variable, prepared with `meshField%InitiateFEVariable`
  TYPE(FEVariable_), INTENT(INOUT) :: ans
  !! scalar quadrature variable that varies in space, with enough
  !! capacity for the quadrature points of the element

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "GetCoefficient()"
#endif

  LOGICAL(LGT) :: isspace, isnodal, isgeo

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL meshField%Get_(globalElement=iel, islocal=math%yes, fevar=fevar)

  isspace = fevar%varType .EQ. fevaropt%space
  isnodal = isspace .AND. (fevar%defineOn .EQ. fevaropt%nodal)
  isgeo = isnodal .AND. (fevar%s(1) .EQ. geoelemsd%nns)

#ifdef DEBUG_VER
  IF (isnodal .AND. .NOT. isgeo) THEN
    CALL AssertError2(fevar%s(1), elemsd%nns, myName, &
                      "a nodal coefficient needs one value per node, "// &
                      "a=number of values, b=elemsd%nns")
  END IF

  IF (isspace .AND. .NOT. isnodal) THEN
    CALL AssertError2(fevar%s(1), elemsd%nips, myName, &
                      "a coefficient at quadrature points needs one "// &
                      "value per point, a=number of values, b=elemsd%nips")
  END IF

  CALL AssertError3(elemsd%nips, ans%capacity, myName, &
                    "a=elemsd%nips, b=ans%capacity")
#endif

  IF (isgeo) THEN
    CALL GetInterpolation_(obj=geoelemsd, ans=ans%val, val=fevar, &
                           tsize=ans%len)
  ELSE
    CALL GetInterpolation_(obj=elemsd, ans=ans%val, val=fevar, &
                           tsize=ans%len)
  END IF

  ans%s(1) = ans%len

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE GetCoefficient
