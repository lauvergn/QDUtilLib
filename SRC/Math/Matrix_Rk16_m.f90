!===============================================================================
!===============================================================================
!This file is part of QDUtil.
!
!===============================================================================
! MIT License
!
! Copyright (c) 2022 David Lauvergnat
!
! Permission is hereby granted, free of charge, to any person obtaining a copy
! of this software and associated documentation files (the "Software"), to deal
! in the Software without restriction, including without limitation the rights
! to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
! copies of the Software, and to permit persons to whom the Software is
! furnished to do so, subject to the following conditions:
!
! The above copyright notice and this permission notice shall be included in all
! copies or substantial portions of the Software.
!
! THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
! IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
! FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
! AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
! LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
! OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
! SOFTWARE.
!===============================================================================
!===============================================================================
MODULE QDUtil_Matrix_Rk16_m
#ifndef __WITHRK16
#define __WITHRK16 1
#endif
#if __WITHRK16 == 1
  USE QDUtil_NumParameters_m
  IMPLICIT NONE

  PRIVATE

  real (kind=Rk16), parameter :: epsi_Matrix_default = TEN**2 * epsilon(1._Rk16)

  PUBLIC :: QDUtil_ludcmp_RK16,QDUtil_lubksb_Rk16

CONTAINS
  SUBROUTINE QDUtil_lubksb_Rk16(a,n,index,b)
    USE QDUtil_NumParameters_m, ONLY : Rk16
    IMPLICIT NONE

    integer,         intent(in)    :: n
    real(kind=Rk16), intent(inout) :: b(n)
    real(kind=Rk16), intent(in)    :: a(n,n)
    integer,         intent(in)    :: index(n)


    real(kind=Rk16)  :: sum
    integer          :: i,j,ii,ll

    ii=0
    DO i=1,n
      ll=index(i)
      sum=b(ll)
      b(ll)=b(i)
      IF (ii /= 0) THEN
         DO j=ii,i-1
           sum=sum-a(i,j)*b(j)
         END DO
      ELSE IF (sum /= 0._Rk16) THEN
        ii=i
      ENDIF
      b(i)=sum
    END DO
    DO i=n,1,-1
      sum=b(i)
      DO j=i+1,n
        sum=sum-a(i,j)*b(j)
      END DO
      b(i)=sum/a(i,i)
    END DO

  END SUBROUTINE QDUtil_lubksb_Rk16
  !================================================================
  !    decomposition de a=l*u (pour la resolution d un systeme d equations
  !     l matrice triangulaire inferieur
  !     u matrice triangulaire superieur
  !
  !    a l u matrices n*n
  !
  !================================================================
  SUBROUTINE QDUtil_ludcmp_Rk16(a,n,vv,index,d)
    USE QDUtil_NumParameters_m, ONLY : Rk16
    USE QDUtil_RW_MatVec_m
    IMPLICIT NONE

    integer,         intent(in)    :: n
    real(kind=Rk16), intent(inout) :: a(n,n),vv(n)
    integer,         intent(inout) :: index(n)
    real(kind=Rk16), intent(inout) :: d

    real (kind=Rk16), parameter :: tiny = epsilon(1._Rk16)

    real(kind=Rk16) :: aamax,sum,dum
    integer         :: i,j,k,imax

    d=1._Rk16
    DO i=1,n
      aamax=0._Rk16
      DO j=1,n
        IF (abs(a(i,j)) > aamax) aamax=abs(a(i,j))
      END DO
      IF (aamax < tiny) STOP "singular matrix"
      vv(i)=1._Rk16/aamax
    END DO


    DO j=1,n

      DO i=1,j-1
        sum=a(i,j)
        DO k=1,i-1
          sum=sum-a(i,k)*a(k,j)
        END DO
        a(i,j)=sum
      END DO

      aamax=0._Rk16
      imax=0
      DO i=j,n
        sum=a(i,j)
        DO k=1,j-1
          sum=sum-a(i,k)*a(k,j)
        END DO
        a(i,j)=sum
        dum=vv(i)*abs(sum)
        IF (dum >= aamax) THEN
         imax=i
         aamax=dum
        ENDIF
      END DO
      IF (imax ==0) THEN
        write(out_unit,*) ' ERROR in QDUtil_ludcmp_Rk16'
        write(out_unit,*) ' imax = 0 !!!'
        write(out_unit,*) ' matrix a:'
        CALL Write_Mat(a,out_unit,4)
        STOP
      END IF

      IF (j /= imax) THEN
        DO k=1,n
          dum=a(imax,k)
          a(imax,k)=a(j,k)
          a(j,k)=dum
        END DO
        d=-d
        vv(imax)=vv(j)
      ENDIF

      index(j)=imax
      IF (a(j,j) == 0._Rk16) a(j,j)=tiny
      IF (j /= n) THEN
        dum=1._Rk16/a(j,j)
        DO i=j+1,n
          a(i,j)=a(i,j)*dum
        END DO
      ENDIF

    END DO

  END SUBROUTINE QDUtil_ludcmp_Rk16
#endif
END MODULE QDUtil_Matrix_Rk16_m