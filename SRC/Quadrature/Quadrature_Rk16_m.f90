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
MODULE QDUtil_Quadrature_Rk16_m
#ifndef __WITHRK16
#define __WITHRK16 1
#endif
#if __WITHRK16 == 1

  USE QDUtil_NumParameters_m, ONLY : out_unit, print_level, Rk16, ZeroTresh_Rk16, &
                                    pi => pi_Rk16, ZeroTresh => ZeroTresh_Rk16
  IMPLICIT NONE

  PRIVATE

  real(kind=Rk16), parameter :: ZERO      = 0._Rk16
  real(kind=Rk16), parameter :: ONE       = 1._Rk16
  real(kind=Rk16), parameter :: TWO       = 2._Rk16
  real(kind=Rk16), parameter :: TEN       = 10._Rk16
  real(kind=Rk16), parameter :: HUNDRED   = 100._Rk16

  real(kind=Rk16), parameter :: HALF      = 0.5_Rk16
  real(kind=Rk16), parameter :: ONETENTH  = 0.1_Rk16
  real(kind=Rk16), parameter :: TWOTENTHS = TWO/TEN

  TYPE Quadrature_Rk16_t
    real (kind=Rk16),  allocatable :: x(:,:) ! x(ndim,nq): grid points
    real (kind=Rk16),  allocatable :: w(:)   ! w(ndim,nq): weights
    character (len=:),  allocatable :: name
    real (kind=Rk16)               :: Sii = -HUGE(ONE) ! errors of the overlap (diagonal)
    real (kind=Rk16)               :: Sij = -HUGE(ONE) ! errors of the overlap (off diagonal)
    real (kind=Rk16),  allocatable :: d0gb(:,:)  ! d0gb(nq,nb)
    real (kind=Rk16),  allocatable :: d0bgw(:,:) ! d0bgw(nb,nq)
  END TYPE Quadrature_Rk16_t

  PUBLIC :: Quadrature_Rk16_t,Init_Quadrature,Init_QuadratureNested
  PUBLIC :: dealloc_Quadrature,Write_Quadrature,Make_d0bgw,Weight_OF_grid
  PUBLIC :: Test_Quadrature_Rk16_QDUtil

  INTERFACE Init_Quadrature
    MODULE PROCEDURE Init_Quadrature_Rk16_QDUtil
  END INTERFACE
  INTERFACE Init_QuadratureNested
    MODULE PROCEDURE Init_QuadratureNested_Rk16_QDUtil
  END INTERFACE
  INTERFACE dealloc_Quadrature
    MODULE PROCEDURE dealloc_Quadrature_Rk16_QDUtil
  END INTERFACE
  INTERFACE Write_Quadrature
    MODULE PROCEDURE Write_Quadrature_Rk16_QDUtil
  END INTERFACE
  INTERFACE Check_Overlap
    MODULE PROCEDURE Check_Overlap_Rk16_QDUtil
  END INTERFACE
  INTERFACE Make_d0bgw
    MODULE PROCEDURE Make_d0bgw_Rk16_QDUtil
  END INTERFACE
  INTERFACE Weight_OF_grid
    MODULE PROCEDURE Weight_OF_grid_Rk16_QDUtil
  END INTERFACE

CONTAINS
  SUBROUTINE Init_Quadrature_Rk16_QDUtil(Quadrature,nq,name,A,B,xc,scale,isym_grid,err)
    USE QDUtil_String_m
    USE QDUtil_diagoRk16_m
    USE QDUtil_RW_MatVec_m
    USE QDUtil_HermiteH_Rk16_m
    USE QDUtil_BoxAB_Rk16_m
    USE QDUtil_Fourier_Rk16_m
    USE QDUtil_LegendreP_Rk16_m
    USE QDUtil_ChebyshevU_Rk16_m
    USE QDUtil_ChebyshevT_Rk16_m
    IMPLICIT NONE

    TYPE (Quadrature_Rk16_t), intent(inout)         :: Quadrature
    integer,                  intent(in)            :: nq
    character (len=*),        intent(in)            :: name
    real (kind=Rk16),         intent(in),  optional :: A,B
    real (kind=Rk16),         intent(in),  optional :: xc,scale
    integer,                  intent(in),  optional :: isym_grid
    integer,                  intent(out), optional :: err


    TYPE(BoxAB_Rk16_t)               :: BoxAB
    TYPE(FourierAB_Rk16_t)           :: FourierAB
    TYPE(HO_Rk16_t)                  :: HO
    TYPE(ChebyshevU_Rk16_t)          :: ChebyshevU
    TYPE(ChebyshevT_Rk16_t)          :: ChebyshevT
    real (kind=Rk16)                 :: xc_loc,scale_loc
    integer                          :: i,isym_grid_loc,err_loc
    real (kind=Rk16), allocatable    :: Xmat(:,:),DVR(:,:),x(:),w(:)
    logical                          :: th

    integer                          :: ib,jb,ib_max,iq,nb
    integer                          :: ErrW
    !---------------------------------------------------------------------
    logical,parameter :: debug= .FALSE.
    !logical,parameter :: debug= .TRUE.
    character (len=*), parameter :: name_sub='Init_Quadrature_Rk16_QDUtil'
    !---------------------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*)
      write(out_unit,*) 'BEGINNING ',name_sub
      write(out_unit,*)
      write(out_unit,*) 'ZeroTresh',ZeroTresh
      write(out_unit,*)
    END IF
    flush(out_unit)
    !---------------------------------------------------------------------
    CALL dealloc_Quadrature(Quadrature)
    err_loc = 0

    IF (present(isym_grid)) THEN
      isym_grid_loc = isym_grid
    ELSE
      isym_grid_loc = 0
    END IF

    !=========================================================================
    IF (nq < 1) THEN
      err_loc = -2
      write(out_unit,*) 'ERROR in Init_Quadrature_Rk16_QDUtil: nq < 1'
      write(out_unit,*) 'nq: ',nq
      IF (.NOT. present(err)) STOP 'ERROR in Init_Quadrature_Rk16_QDUtil: nq < 1'
    END IF
    nb = nq
    !=========================================================================

    !=========================================================================
    IF (TO_lowercase(name) == 'fourierab' .OR. TO_lowercase(name) == 'boxab') THEN
      IF (present(A) .AND. present(B)) THEN
        IF (B <= A) THEN
          err_loc = -2
          write(out_unit,*) 'ERROR in Init_Quadrature_Rk16_QDUtil: B <= A for FourierAB or BoxAB quadrature'
          write(out_unit,*) 'A,B: ',A,B
          IF (.NOT. present(err)) &
            STOP 'ERROR in Init_Quadrature_Rk16_QDUtil: B <= A for FourierAB or BoxAB quadrature'
        END IF
      ELSE ! A or B are not present
        err_loc = -2
        write(out_unit,*) 'ERROR in Init_Quadrature_Rk16_QDUtil: A and B must be present for FourierAB or BoxAB quadrature'
        write(out_unit,*) 'present(A),present(B): ',present(A),present(B)
        IF (.NOT. present(err)) &
          STOP 'ERROR in Init_Quadrature_Rk16_QDUtil: A and B must be present for FourierAB or BoxAB quadrature'
      END IF
    END IF
    !=========================================================================

    !=========================================================================
    xc_loc = ZERO
    IF (present(xc)) xc_loc = xc
    scale_loc = ONE
    IF (present(scale)) scale_loc = scale

    IF (scale_loc <= ZERO) THEN
      err_loc = -2
      write(out_unit,*) 'ERROR in Init_Quadrature_Rk16_QDUtil: the scale factor (scale) is <= ZERO'
      write(out_unit,*) 'present(scale): ',present(scale)
      write(out_unit,*) 'scale_loc:      ',scale_loc
      IF (.NOT. present(err)) &
        STOP 'ERROR in Init_Quadrature_Rk16_QDUtil: the scale factor (scale) is <= ZERO'
    END IF
    !=========================================================================

    !=========================================================================
    IF (err_loc == 0) THEN
      Quadrature%name = name
      SELECT CASE(TO_lowercase(name))
      CASE ('fourier')
        FourierAB = FourierAB_Rk16_t(A=-PI,B=PI,ReNorm=.TRUE.,isym_grid=isym_grid_loc)
        CALL Fourier_Quadrature(x,w,nq,FourierAB,err_loc)
       
        IF (err_loc == 0) THEN
          Quadrature%x = reshape(x,shape=[1,nq])
          Quadrature%w = w
         
          allocate(Quadrature%d0gb(nq,nb))
          CALL TabGB_Fourier(Quadrature%d0gb,x,FourierAB)
        END IF
       
      CASE ('fourierab')
        FourierAB = FourierAB_Rk16_t(A=A,B=B,ReNorm=.TRUE.,isym_grid=isym_grid_loc)
        CALL Fourier_Quadrature(x,w,nq,FourierAB,err_loc)
       
        IF (err_loc == 0) THEN
          Quadrature%x = reshape(x,shape=[1,nq])
          Quadrature%w = w
         
          allocate(Quadrature%d0gb(nq,nb))
          CALL TabGB_Fourier(Quadrature%d0gb,x,FourierAB)
        END IF
      CASE ('sine')
        BoxAB = BoxAB_Rk16_t(A=ZERO,B=PI,ReNorm=.TRUE.,isym_grid=isym_grid_loc)
        CALL BoxAB_Quadrature(x,w,nq,BoxAB,err_loc)
       
        IF (err_loc == 0) THEN
          Quadrature%x = reshape(x,shape=[1,nq])
          Quadrature%w = w
         
          allocate(Quadrature%d0gb(nq,nb))
          CALL TabGB_BoxAB(Quadrature%d0gb,x,BoxAB)
        END IF
      CASE ('boxab')
        BoxAB = BoxAB_Rk16_t(A=A,B=B,ReNorm=.TRUE.,isym_grid=isym_grid_loc)
        CALL BoxAB_Quadrature(x,w,nq,BoxAB,err_loc)
       
        IF (err_loc == 0) THEN
          Quadrature%x = reshape(x,shape=[1,nq])
          Quadrature%w = w
         
          allocate(Quadrature%d0gb(nq,nb))
          CALL TabGB_BoxAB(Quadrature%d0gb,x,BoxAB)
        END IF
      CASE ('chebyshevt','chebyshevt_costh')
        th = (TO_lowercase(name) == 'chebyshevt_costh' )
        ChebyshevT = ChebyshevT_Rk16_t(ReNorm=.TRUE.,WithWeight=.FALSE.,th=th)
        CALL ChebyshevT_Quadrature(x,w,nq,ChebyshevT,err_loc)
       
        IF (err_loc == 0) THEN
          Quadrature%x = reshape(x,shape=[1,nq])
          Quadrature%w = w
         
          allocate(Quadrature%d0gb(nq,nb))
          CALL TabGB_ChebyshevT(Quadrature%d0gb,x,ChebyshevT%WithWeight,ChebyshevT%th,ChebyshevT%ReNorm)
        END IF
     CASE ('chebyshevu','chebyshevu_costh')
        th = (TO_lowercase(name) == 'chebyshevu_costh' )
        ChebyshevU = ChebyshevU_Rk16_t(ReNorm=.TRUE.,WithWeight=.FALSE.,th=th)
        CALL ChebyshevU_Quadrature(x,w,nq,ChebyshevU,err_loc)
       
        IF (err_loc == 0) THEN
          Quadrature%x = reshape(x,shape=[1,nq])
          Quadrature%w = w
         
          allocate(Quadrature%d0gb(nq,nb))
          CALL TabGB_ChebyshevU(Quadrature%d0gb,x,ChebyshevU%WithWeight,ChebyshevU%th,ChebyshevU%ReNorm)
        END IF
      CASE ('ho','hermiteh')
        allocate(x(nq))
        allocate(DVR(nq,nq))
       
        allocate(Xmat(nq,nq))
        CALL X_HermiteH(Xmat)
        IF (debug) CALL Write_Mat(Xmat,nio=out_unit,nbcol=5,info='Xmat')
        CALL diagonalizationRk16(Xmat,x,DVR)
        IF (debug) CALL Write_Mat(DVR,nio=out_unit,nbcol=5,info='DVR')
        Quadrature%x = reshape(x,shape=[1,nq])
       
        allocate(Quadrature%d0gb(nq,nb))
        allocate(Quadrature%w(nq))
        CALL TabGB_HermiteH(Quadrature%d0gb,x,gauss=.TRUE.,renorm=.TRUE.)
       
        ! weight
        DO iq=1,nq
          ib_max = maxloc(abs(Quadrature%d0gb(iq,:)),dim=1)
          Quadrature%w(iq) = (DVR(ib_max,iq)/Quadrature%d0gb(iq,ib_max))**2
        END DO
        !CALL Weight_OF_grid(Quadrature%w,d0gb,nb,nq,ErrW)

        IF (TO_lowercase(name) == 'ho') THEN
          HO = HO_Rk16_t(xc=xc_loc,scale=scale_loc,ReNorm=.TRUE.)
          x = x/HO%Scale + HO%xc
          Quadrature%x = reshape(x,shape=[1,nq])
          Quadrature%w = Quadrature%w * HO%Scale
          CALL TabGB_HO(Quadrature%d0gb,x,HO)
        END IF

      CASE ('legendrep','pl0')
        allocate(x(nq))
        allocate(DVR(nq,nq))
       
        allocate(Xmat(nq,nq))
        CALL X_LegendreP(Xmat)
        IF (debug) CALL Write_Mat(Xmat,nio=out_unit,nbcol=5,info='Xmat')
        CALL diagonalizationRk16(Xmat,x,DVR)
        IF (debug) CALL Write_Mat(DVR,nio=out_unit,nbcol=5,info='DVR')
        Quadrature%x = reshape(x,shape=[1,nq])
       
        allocate(Quadrature%d0gb(nq,nb))
        allocate(Quadrature%w(nq))
        CALL TabGB_LegendreP(Quadrature%d0gb,x,renorm=.TRUE.)
       
        ! weights
        DO iq=1,nq
          ib_max = maxloc(abs(Quadrature%d0gb(iq,:)),dim=1)
          Quadrature%w(iq) = (DVR(ib_max,iq)/Quadrature%d0gb(iq,ib_max))**2
        END DO

      CASE default
        err_loc = -3
        IF (.NOT. present(err)) &
          STOP 'ERROR in Init_Quadrature_Rk16_QDUtil: no default quadrature'
      END SELECT
    END IF
    !=========================================================================

    !=========================================================================
    IF (err_loc == 0) THEN
      CALL Make_d0bgw(Quadrature)
      CALL Check_Overlap(Quadrature,nio=out_unit,ZeroTresh_Overlap=(ZeroTresh_Rk16*10))
      IF (abs(Quadrature%Sii) >= nb*ZeroTresh .OR. abs(Quadrature%Sij) >= nb*ZeroTresh) err_loc = 1
    END IF
    !=========================================================================

    IF (allocated(x))    deallocate(x)
    IF (allocated(w))    deallocate(w)
    IF (allocated(Xmat)) deallocate(Xmat)
    IF (allocated(DVR))  deallocate(DVR)

    IF (present(err)) err = err_loc
    !---------------------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'err_loc: ',err_loc
      CALL Write_Quadrature(Quadrature)
      write(out_unit,*) 'END ',name_sub
    END IF
    !---------------------------------------------------------------------
  END SUBROUTINE Init_Quadrature_Rk16_QDUtil
  SUBROUTINE Init_QuadratureNested_Rk16_QDUtil(Quadrature,nb,nq_max,name,A,B,xc,scale,isym_grid,err)
    USE QDUtil_String_m
    USE QDUtil_RW_MatVec_m
    IMPLICIT NONE

    TYPE (Quadrature_Rk16_t), intent(inout)         :: Quadrature ! default type (with Rkind)
    integer,                  intent(in)            :: nb,nq_max
    character (len=*),        intent(in)            :: name
    real (kind=Rk16),         intent(in),  optional :: A,B
    real (kind=Rk16),         intent(in),  optional :: xc,scale
    integer,                  intent(in),  optional :: isym_grid
    integer,                  intent(out), optional :: err


    TYPE (Quadrature_Rk16_t)        :: QuadratureNested

    real (kind=Rk16)                :: A_loc,B_loc
    real (kind=Rk16)                :: xc_loc,scale_loc
    integer                         :: isym_grid_loc,err_loc,err_weight

    integer                         :: i
    integer                         :: ib,jb,ib_max,iq,nq,dnq

    !---------------------------------------------------------------------
    logical,parameter :: debug= .FALSE.
    !logical,parameter :: debug= .TRUE.
    character (len=*), parameter :: name_sub='Init_QuadratureNested_Rk16_QDUtil'
    !---------------------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*)
      write(out_unit,*) 'BEGINNING ',name_sub
      write(out_unit,*)  'nb,nq_max',nb,nq_max
      write(out_unit,*)
    END IF
    flush(out_unit)
    !---------------------------------------------------------------------
    CALL dealloc_Quadrature(Quadrature)
    err_loc = 0

    IF (present(isym_grid)) THEN
      isym_grid_loc = isym_grid
    ELSE
      isym_grid_loc = 0
    END IF

    !=========================================================================
    IF (nb < 1) THEN
      err_loc = -2
      write(out_unit,*) 'ERROR in ',name_sub,' : nb < 1'
      write(out_unit,*) 'nb: ',nb
      IF (.NOT. present(err)) STOP 'ERROR in Init_QuadratureNested_Rk16_QDUtil: nb < 1'
    END IF
    IF (mod(nq_max,2) == 0 .OR.  nq_max < nb) THEN
      err_loc = -2
      write(out_unit,*) 'ERROR in ',name_sub,' : wrong nq_max value'
      write(out_unit,*) ' => nq_max value MUST be odd and larger or equal than nb'
      write(out_unit,*) 'nq_max: ',nq_max
      write(out_unit,*) 'nb:     ',nb
      IF (.NOT. present(err)) STOP 'ERROR in Init_QuadratureNested_Rk16_QDUtil: wrong nq_max value'
    END IF
    nq  = min(nq_max,2*nb-1)
    dnq = nq_max - nq
    write(out_unit,*) 'nb,nq,nq_max',nb,nq,nq_max
    !=========================================================================

    !=========================================================================
    IF (TO_lowercase(name) == 'fourierab' .OR. TO_lowercase(name) == 'boxab') THEN
      IF (present(A) .AND. present(B)) THEN
        IF (B <= A) THEN
          err_loc = -2
          write(out_unit,*) 'ERROR in ',name_sub,': B <= A for FourierAB or BoxAB quadrature'
          write(out_unit,*) 'A,B: ',A,B
          IF (.NOT. present(err)) &
            STOP 'ERROR in Init_QuadratureNested_Rk16_QDUtil: B <= A for FourierAB or BoxAB quadrature'
        END IF
      ELSE ! A or B are not present
        err_loc = -2
        write(out_unit,*) 'ERROR in ',name_sub,': A and B must be present for FourierAB or BoxAB quadrature'
        write(out_unit,*) 'present(A),present(B): ',present(A),present(B)
        IF (.NOT. present(err)) &
          STOP 'ERROR in Init_QuadratureNested_Rk16_QDUtil: A and B must be present for FourierAB or BoxAB quadrature'
      END IF
    END IF
    A_loc = ZERO
    IF (present(A)) A_loc = A
    B_loc = PI
    IF (present(B)) B_loc = B
    !=========================================================================

    !=========================================================================
    xc_loc = ZERO
    IF (present(xc)) xc_loc = xc
    scale_loc = ONE
    IF (present(scale)) scale_loc = scale

    IF (scale_loc <= ZERO) THEN
      err_loc = -2
      write(out_unit,*) 'ERROR in ',name_sub,': the scale factor (scale) is <= ZERO'
      write(out_unit,*) 'present(scale): ',present(scale)
      write(out_unit,*) 'scale_loc:      ',scale_loc
      IF (.NOT. present(err)) &
        STOP 'ERROR in Init_QuadratureNested_Rk16_QDUtil: the scale factor (scale) is <= ZERO'
    END IF
    !=========================================================================
    IF (err_loc == 0) THEN
      CALL Init_Quadrature(Quadrature,nq=nq_max,name=name,                       &
                           xc=xc_loc,scale=scale_loc,A=A_loc,B=B_loc,            &
                           isym_grid=isym_grid_loc,err=err_loc)
    END IF

    IF (err_loc == 0) THEN
      IF (dnq == 0) THEN
        write(out_unit,*) 'nq = nq_max: skip weight calculation'
      ELSE
        QuadratureNested      = Quadrature
        QuadratureNested%x    = Quadrature%x(:, 1+dnq/2:nq_max-dnq/2)
        QuadratureNested%d0gb = Quadrature%d0gb(1+dnq/2:nq_max-dnq/2,1:nb)

        write(out_unit,*) 'QuadratureNested%x       ',QuadratureNested%x

        QuadratureNested%w = QuadratureNested%x(1,:) ! for the allocation
        CALL Weight_OF_grid(QuadratureNested%w,QuadratureNested%d0gb,nb,nq,err_loc)
        CALL Make_d0bgw(QuadratureNested)
        Quadrature = QuadratureNested
      END IF
    END IF

    IF (err_loc == 0) THEN 
      CALL Check_Overlap(Quadrature,nio=out_unit,ZeroTresh_Overlap=(ZeroTresh*100))
    END IF

    IF (present(err)) err = err_loc
    !---------------------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'err_loc: ',err_loc
      CALL Write_Quadrature(Quadrature)
      write(out_unit,*) 'END ',name_sub
    END IF
    !---------------------------------------------------------------------
  END SUBROUTINE Init_QuadratureNested_Rk16_QDUtil
  SUBROUTINE dealloc_Quadrature_Rk16_QDUtil(Quadrature)
    IMPLICIT NONE

    TYPE (Quadrature_Rk16_t), intent(inout)        :: Quadrature

    IF (allocated(Quadrature%name)) deallocate(Quadrature%name)
    IF (allocated(Quadrature%x))    deallocate(Quadrature%x)
    IF (allocated(Quadrature%w))    deallocate(Quadrature%w)

    Quadrature%Sii = -HUGE(ONE)
    Quadrature%Sij = -HUGE(ONE)

    IF (allocated(Quadrature%d0gb))  deallocate(Quadrature%d0gb)
    IF (allocated(Quadrature%d0bgw)) deallocate(Quadrature%d0bgw)

  END SUBROUTINE dealloc_Quadrature_Rk16_QDUtil
  SUBROUTINE Check_Overlap_Rk16_QDUtil(Quadrature,nio,ZeroTresh_Overlap)
    USE QDUtil_RW_MatVec_m
    USE QDUtil_String_m
    IMPLICIT NONE

    TYPE (Quadrature_Rk16_t), intent(inout)        :: Quadrature
    integer,                  intent(in)           :: nio
    real(kind=Rk16),          intent(in), optional :: ZeroTresh_Overlap

    integer :: ib,jb,ib_max,iq,nb,nq
    real (kind=Rk16), allocatable   :: S(:,:)
    real (kind=Rk16) :: Sii,Sij

    real (kind=Rk16) :: ZeroTresh_loc

    !---------------------------------------------------------------------
    logical,parameter :: debug= .FALSE.
    !logical,parameter :: debug= .TRUE.
    character (len=*), parameter :: name_sub='Check_Overlap_Rk16_QDUtil'
    !---------------------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*)
      write(out_unit,*) 'BEGINNING ',name_sub
      write(out_unit,*)
    END IF
    !---------------------------------------------------------------------
    IF (present(ZeroTresh_Overlap)) THEN
      ZeroTresh_loc = ZeroTresh_Overlap
    ELSE
      ZeroTresh_loc = ZeroTresh
    END IF

    nb = size(Quadrature%d0gb,dim=2)

    S = matmul(Quadrature%d0bgw,Quadrature%d0gb)
    Sii = ZERO
    Sij = ZERO
    DO ib=1,nb
      Sii = max(Sii,abs(S(ib,ib)-ONE))
      Sij = max(Sij,maxval(abs(S(1:ib-1,ib))))
      Sij = max(Sij,maxval(abs(S(ib+1:nb,ib))))
    END DO
    Quadrature%Sii = Sii
    Quadrature%Sij = Sij

    IF (debug .OR. print_level >= 2 .OR. Sii > ZeroTresh_loc .OR. Sij > ZeroTresh_loc ) THEN
      write(nio,*) 'In Check_Overlap_Rk16_QDUtil:'
      write(nio,*) 'ZeroTresh_loc',ZeroTresh_loc
      write(nio,*) 'Sii,Sij',Quadrature%Sii,Quadrature%Sij
      write(nio,*)
      CALL write_Mat(S,nio=nio,nbcol=5,info='S')
      write(nio,*)
    ELSE
      IF (print_level == 1 ) write(nio,*) 'Sii,Sij',Quadrature%Sii,Quadrature%Sij
    END IF

    IF (allocated(S))     deallocate(S)

    !---------------------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'END ',name_sub
    END IF
    !---------------------------------------------------------------------
  END SUBROUTINE Check_Overlap_Rk16_QDUtil
  SUBROUTINE Make_d0bgw_Rk16_QDUtil(Quadrature)
    USE QDUtil_RW_MatVec_m
    USE QDUtil_String_m
    IMPLICIT NONE

    TYPE (Quadrature_Rk16_t), intent(inout)        :: Quadrature

    integer :: ib,nb,nq

    !---------------------------------------------------------------------
    logical,parameter :: debug= .FALSE.
    !logical,parameter :: debug= .TRUE.
    character (len=*), parameter :: name_sub='Make_d0bgw_Rk16_QDUtil'
    !---------------------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*)
      write(out_unit,*) 'BEGINNING ',name_sub
      write(out_unit,*)
    END IF
    !---------------------------------------------------------------------

    nq = size(Quadrature%d0gb,dim=1)
    nb = size(Quadrature%d0gb,dim=2)
    IF (allocated(Quadrature%d0bgw)) deallocate(Quadrature%d0bgw)
    allocate(Quadrature%d0bgw(nb,nq))
    DO ib=1,nb
      Quadrature%d0bgw(ib,:) = Quadrature%d0gb(:,ib) * Quadrature%w(:)
    END DO

    !---------------------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'END ',name_sub
    END IF
    !---------------------------------------------------------------------
  END SUBROUTINE Make_d0bgw_Rk16_QDUtil
  SUBROUTINE Weight_OF_grid_Rk16_QDUtil(w,d0RGB,nb,nq,err_weight)
    USE QDUtil_Matrix_m
    IMPLICIT NONE
    integer,          intent(in)              :: nb,nq
    real (kind=Rk16), intent(inout)           :: W(nq)
    real (kind=Rk16), intent(in)              :: d0RGB(nq,nb)
    integer,          intent(inout), optional :: err_weight

    !---------- working variables ----------------------------------------
    !integer          :: nbb = (nb+1)*nb/2
    real (kind=Rk16) :: A((nb+1)*nb/2,nq)
    real (kind=Rk16) :: B((nb+1)*nb/2)

    real (kind=Rk16) :: AtA(nq,nq)
    real (kind=Rk16) :: AtB(nq)
    real (kind=Rk16) :: MaxErr,ErrW((nb+1)*nb/2)
    integer          :: i,j,ij,nb_neg

    real (kind=Rk16), allocatable :: work(:)
    integer,          allocatable :: indx(:)
    real(kind=RK16)               :: d
    !---------------------------------------------------------------------
    logical,parameter :: debug= .FALSE.
    !logical,parameter :: debug= .TRUE.
    character (len=*), parameter :: name_sub='Weight_OF_grid_Rk16_QDUtil'
    !---------------------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*)
      write(out_unit,*) 'BEGINNING ',name_sub
      write(out_unit,*)  'nb,nq',nb,nq
      write(out_unit,*)  'nbb',(nb+1)*nb/2
      write(out_unit,*) 'shape W   ',shape(W)
      write(out_unit,*) 'shape ErrW',shape(ErrW)
      write(out_unit,*) 'shape A   ',shape(A)
      write(out_unit,*) 'shape B   ',shape(B)
      write(out_unit,*) 'shape AtA ',shape(AtA)
      write(out_unit,*) 'shape AtB ',shape(AtB)
    END IF
    !---------------------------------------------------------------------
    IF (present(err_weight)) err_weight = 0

    ! matrices of the linear (rectangular) system A.W=B
    ij = 0
    B(:) = ZERO
    DO i=1,nb
    DO j=i,nb
      ij = ij + 1
      IF (i == j) B(ij) = ONE
      A(ij,:) = d0RGB(:,i)*d0RGB(:,j)
    END DO
    END DO

    ! matrices of the linear (square nq*nq) system AtA.W=AtB
    AtA(:,:) = matmul(transpose(A),A)
    AtB(:)   = matmul(transpose(A),B)

    ! Solve the linear system AtA.W=AtB
    !BLOCK
      !real (kind=Rk16), allocatable :: work(:)
      !integer,          allocatable :: indx(:)
      !real(kind=RK16)               :: d
       W = AtB

      allocate(work(nq))
      allocate(indx(nq))
 
      CALL QDUtil_ludcmp_RK16(AtA,nq,work,indx,d)
      CALL QDUtil_lubksb_Rk16(AtA,nq,indx,W)
 
      deallocate(work)
      deallocate(indx)
      !W = LinearSys_Solve(AtA,AtB)
    !END BLOCK

    ErrW = matmul(A,W)-B
    !MaxErr = sqrt(dot_product(ErrW,ErrW))
    MaxErr = maxval(abs(ErrW))
    IF (MaxErr > ZeroTresh) THEN
      write(out_unit,*) 'WARNING in ',name_sub,': The weight error is larger than',ZeroTresh
      write(out_unit,*) 'error weights: ',MaxErr
      IF (MaxErr > ONETENTH**6) THEN
        write(out_unit,*) 'ERROR in ',name_sub,': The weight error is larger than 10^-6'
        IF (present(err_weight)) THEN
          err_weight = 1
        ELSE
          ERROR STOP 'ERROR in Weight_OF_grid_Rk16_QDUtil: The weight error is too large.'
        END IF
      END IF
    ELSE
      write(out_unit,*) 'error weights: ',MaxErr
    END IF
    nb_neg = count(W<ZERO)
    IF (nb_neg > 0) THEN
      write(out_unit,*) 'WARNING in ',name_sub,': Some weights are negative, nb_neg',nb_neg
      write(out_unit,*) 'w',W
    END IF

    !---------------------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'w',W
      write(out_unit,*) 'END ',name_sub
    END IF
    !---------------------------------------------------------------------
  END SUBROUTINE Weight_OF_grid_Rk16_QDUtil
  SUBROUTINE Write_Quadrature_Rk16_QDUtil(Quadrature,nio,info)
    USE QDUtil_String_m
    IMPLICIT NONE
    TYPE (Quadrature_Rk16_t), intent(in)           :: Quadrature
    integer,                  intent(in), optional :: nio
    character (len=*),        intent(in), optional :: info

    integer :: i,nio_loc

    nio_loc = out_unit
    IF (present(nio)) nio_loc = nio

    write(nio_loc,'(a)') '======================================================================='
    IF (present(info)) write(nio_loc,'(a)') info

    IF (allocated(Quadrature%name)) THEN 
      write(nio_loc,'(2a)') '== Quadrature for basis set: ',Quadrature%name
    ELSE
      write(nio_loc,'(a)') '== Quadrature for basis set: no name yet'
    END IF
    IF (allocated(Quadrature%x) .AND. allocated(Quadrature%w)) THEN 
      write(nio_loc,*) 'nq: ',size(Quadrature%w)
    ELSE
      write(nio_loc,*) 'nq: not initialized'
    END IF
    IF (Quadrature%Sii /= -HUGE(ONE) .OR. Quadrature%Sii /= -HUGE(ONE)) THEN
      write(nio_loc,*) 'Sii,Sij (errors on the overlap)',Quadrature%Sii,Quadrature%Sij
    ELSE
      write(nio_loc,*) 'Sii,Sij (errors on the overlap): -HUGE, -HUGE'
    END IF

    IF (allocated(Quadrature%x)) THEN
      DO i=1,size(Quadrature%x,dim=1)
        write(nio_loc,*) 'x(' // TO_string(i) // ',:): ',(Quadrature%x(i,:))
      END DO
    ELSE
      write(nio_loc,'(a)') 'Quadrature%x is not allocated'
    END IF
    IF (allocated(Quadrature%w)) THEN
        write(nio_loc,*) 'w(:):   ',Quadrature%w
    ELSE
      write(nio_loc,'(a)') 'Quadrature%w is not allocated'
    END IF
    write(nio_loc,'(a)') '======================================================================='

  END SUBROUTINE Write_Quadrature_Rk16_QDUtil

  SUBROUTINE Test_Quadrature_Rk16_QDUtil()
    USE QDUtil_NumParameters_m, ONLY : set_print_level, out_unit
    IMPLICIT NONE

    !----- for debuging --------------------------------------------------
    character (len=*), parameter :: name_sub='Test_Quadrature_Rk16_QDUtil'
    logical, parameter :: debug = .FALSE.
    !logical, parameter :: debug = .TRUE.
    !-----------------------------------------------------------

    CALL set_print_level(prtlev=1,force=.TRUE.)
    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'BEGINNING ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------

    CALL Test_QuadratureSine_Rk16_QDUtil()
    CALL Test_QuadratureFourier_Rk16_QDUtil()
    CALL Test_QuadratureHO_Rk16_QDUtil()
    CALL Test_QuadratureLegendre_Rk16_QDUtil()
    CALL Test_QuadratureChebyshevT_Rk16_QDUtil()
    CALL Test_QuadratureChebyshevT_costh_Rk16_QDUtil()
    CALL Test_QuadratureChebyshevU_Rk16_QDUtil()
    CALL Test_QuadratureChebyshevU_costh_Rk16_QDUtil()

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'END ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------

  END SUBROUTINE Test_Quadrature_Rk16_QDUtil
  
  SUBROUTINE Test_QuadratureSine_Rk16_QDUtil()
    USE QDUtil_Test_m
    USE QDUtil_String_m
    IMPLICIT NONE

    TYPE (test_t)                    :: test_var
    logical                          :: res_test

    TYPE (Quadrature_Rk16_t) :: xw
    integer :: nq,isym_grid,err_grid
    logical :: skip
    character (len=:), allocatable :: info_grid
    character (len=:), allocatable :: name_grid

    !----- for debuging --------------------------------------------------
    character (len=*), parameter :: name_sub='Test_QuadratureSine_Rk16_QDUtil'
    logical, parameter :: debug = .FALSE.
    !logical, parameter :: debug = .TRUE.
    !-----------------------------------------------------------

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'BEGINNING ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------
    CALL Initialize_Test(test_var,test_name='QuadratureSine_Rk16')

    !========================================================================================
    ! sine quadrature test
    name_grid = 'sine'
    DO nq=1,8
      info_grid = name_grid // ' quadrature_nq=' // TO_string(nq)

      CALL Init_Quadrature(xw,nq=nq,name=name_grid,err=err_grid)
      res_test = (err_grid ==0)
      CALL Logical_Test(test_var,test1=res_test,info=(info_grid // ': Overlap check: T = ' // TO_string(res_test)))
      IF (.NOT. res_test .OR. debug) THEN
        CALL Write_Quadrature(xw,nio=test_var%test_log_file_unit)
      END IF
    END DO

    ! BoxAB quadrature test
    nq=10
    name_grid = 'BoxAB'
    info_grid = name_grid // ' quadrature_nq=' // TO_string(nq)

    CALL Init_Quadrature(xw,nq=nq,A=-ONE,B=ONE,name=name_grid,err=err_grid)
    res_test = (err_grid ==0)
    CALL Logical_Test(test_var,test1=res_test,info=(info_grid // ': Overlap check: T = ' // TO_string(res_test)))
    IF (.NOT. res_test .OR. debug) THEN
      CALL Write_Quadrature(xw,nio=test_var%test_log_file_unit)
    END IF
    !========================================================================================

    CALL Finalize_Test(test_var)

    !========================================================================================
    CALL dealloc_Quadrature(xw)

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'END ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------

  END SUBROUTINE Test_QuadratureSine_Rk16_QDUtil
  SUBROUTINE Test_QuadratureFourier_Rk16_QDUtil()
    USE QDUtil_Test_m
    USE QDUtil_String_m
    IMPLICIT NONE

    TYPE (test_t)                    :: test_var
    logical                          :: res_test

    TYPE (Quadrature_Rk16_t) :: xw
    integer :: nq,isym_grid,err_grid
    logical :: skip
    character (len=:), allocatable :: info_grid
    character (len=:), allocatable :: name_grid

    !----- for debuging --------------------------------------------------
    character (len=*), parameter :: name_sub='Test_QuadratureFourier_Rk16_QDUtil'
    logical, parameter :: debug = .FALSE.
    !logical, parameter :: debug = .TRUE.
    !-----------------------------------------------------------

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'BEGINNING ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------
    CALL Initialize_Test(test_var,test_name='QuadratureFourier_Rk16')

  
    !========================================================================================
    ! Fourier quadrature test
    nq=9
    name_grid = 'Fourier'
    DO nq=1,8
    DO isym_grid=-1,1
      info_grid = name_grid // ' quadrature_isym' // TO_string(isym_grid) // '_nq=' // TO_string(nq)

      skip = (mod(nq,2) == 0 .AND. isym_grid /= 0)
      IF (skip) CYCLE
      CALL Init_Quadrature(xw,nq=nq,name=name_grid,isym_grid=isym_grid,err=err_grid)
      res_test = (err_grid ==0)
      CALL Logical_Test(test_var,test1=res_test,info=(info_grid // ', Overlap check: T = ' // TO_string(res_test)))
      IF (.NOT. res_test .OR. debug) THEN
        CALL Write_Quadrature(xw,nio=test_var%test_log_file_unit)
      END IF
    END DO
    END DO

    ! FourierAB (-1.,1.)
    nq=7
    isym_grid = 0
    name_grid = 'FourierAB'
    info_grid = name_grid // ' quadrature_isym' // TO_string(isym_grid) // '_nq=' // TO_string(nq)

    CALL Init_Quadrature(xw,nq=nq,name=name_grid,A=-ONE,B=ONE,isym_grid=isym_grid,err=err_grid)
    res_test = (err_grid == 0)
    CALL Logical_Test(test_var,test1=res_test,info=(info_grid // ': Overlap check: T = ' // TO_string(res_test)))
    IF (.NOT. res_test .OR. debug) THEN
      CALL Write_Quadrature(xw,nio=test_var%test_log_file_unit)
    END IF
    !========================================================================================

    CALL Finalize_Test(test_var)

    !========================================================================================
    CALL dealloc_Quadrature(xw)

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'END ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------

  END SUBROUTINE Test_QuadratureFourier_Rk16_QDUtil

    SUBROUTINE Test_QuadratureHO_Rk16_QDUtil()
    USE QDUtil_Test_m
    USE QDUtil_String_m
    IMPLICIT NONE

    TYPE (test_t)                    :: test_var
    logical                          :: res_test

    TYPE (Quadrature_Rk16_t) :: xw
    integer :: nq,isym_grid,err_grid
    logical :: skip
    character (len=:), allocatable :: info_grid
    character (len=:), allocatable :: name_grid

    !----- for debuging --------------------------------------------------
    character (len=*), parameter :: name_sub='Test_QuadratureHO_Rk16_QDUtil'
    logical, parameter :: debug = .FALSE.
    !logical, parameter :: debug = .TRUE.
    !-----------------------------------------------------------

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'BEGINNING ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------
    CALL Initialize_Test(test_var,test_name='QuadratureHO_Rk16')

    !========================================================================================
    ! HO quadrature test
    name_grid = 'HermiteH'
    nq = 65
    info_grid = name_grid // ' quadrature_nq=' // TO_string(nq)
    CALL Init_Quadrature(xw,nq=nq,name=name_grid,err=err_grid)
    res_test = (err_grid ==0)
    CALL Logical_Test(test_var,test1=res_test,info=(info_grid // ': Overlap check: T = ' // TO_string(res_test)))
    IF (.NOT. res_test .OR. debug) THEN
      CALL Write_Quadrature(xw,nio=test_var%test_log_file_unit)
    END IF

    name_grid = 'HO'
    nq = 11
    info_grid = name_grid // '_xc1._scale0.5' // ' quadrature_nq=' // TO_string(nq)
    CALL Init_Quadrature(xw,nq=nq,name=name_grid,xc=ONE,scale=HALF,err=err_grid)
    res_test = (err_grid ==0)
    CALL Logical_Test(test_var,test1=res_test,info=(info_grid // ': Overlap check: T = ' // TO_string(res_test)))
    IF (.NOT. res_test .OR. debug) THEN
      CALL Write_Quadrature(xw,nio=test_var%test_log_file_unit)
    END IF
    !========================================================================================

    CALL Finalize_Test(test_var)

    !========================================================================================
    CALL dealloc_Quadrature(xw)

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'END ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------

  END SUBROUTINE Test_QuadratureHO_Rk16_QDUtil
  SUBROUTINE Test_QuadratureLegendre_Rk16_QDUtil()
    USE QDUtil_Test_m
    USE QDUtil_String_m
    IMPLICIT NONE

    TYPE (test_t)                    :: test_var
    logical                          :: res_test

    TYPE (Quadrature_Rk16_t) :: xw
    integer :: nq,isym_grid,err_grid
    logical :: skip
    character (len=:), allocatable :: info_grid
    character (len=:), allocatable :: name_grid

    !----- for debuging --------------------------------------------------
    character (len=*), parameter :: name_sub='Test_QuadratureLegendre_Rk16_QDUtil'
    logical, parameter :: debug = .FALSE.
    !logical, parameter :: debug = .TRUE.
    !-----------------------------------------------------------

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'BEGINNING ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------
    CALL Initialize_Test(test_var,test_name='QuadratureLegendre_Rk16')

    !========================================================================================
    ! HO quadrature test
    name_grid = 'LegendreP'
    nq = 127
    info_grid = name_grid // ' quadrature_nq=' // TO_string(nq)
    CALL Init_Quadrature(xw,nq=nq,name=name_grid,err=err_grid)
    res_test = (err_grid ==0)
    CALL Logical_Test(test_var,test1=res_test,info=(info_grid // ': Overlap check: T = ' // TO_string(res_test)))
    IF (.NOT. res_test .OR. debug) THEN
      CALL Write_Quadrature(xw,nio=test_var%test_log_file_unit)
    END IF

    CALL Finalize_Test(test_var)

    !========================================================================================
    CALL dealloc_Quadrature(xw)

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'END ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------

  END SUBROUTINE Test_QuadratureLegendre_Rk16_QDUtil

  SUBROUTINE Test_QuadratureChebyshevT_Rk16_QDUtil()
    USE QDUtil_Test_m
    USE QDUtil_String_m
    IMPLICIT NONE

    TYPE (test_t)                    :: test_var
    logical                          :: res_test

    TYPE (Quadrature_Rk16_t) :: xw
    integer :: nq,isym_grid,err_grid
    logical :: skip
    character (len=:), allocatable :: info_grid
    character (len=:), allocatable :: name_grid

    !----- for debuging --------------------------------------------------
    character (len=*), parameter :: name_sub='Test_QuadratureChebyshevT_Rk16_QDUtil'
    !logical, parameter :: debug = .FALSE.
    logical, parameter :: debug = .TRUE.
    !-----------------------------------------------------------

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'BEGINNING ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------
    CALL Initialize_Test(test_var,test_name='QuadratureChebyshevT_Rk16')

    !========================================================================================
    name_grid = 'ChebyshevT'
    nq = 127
    info_grid = name_grid // ' quadrature_nq=' // TO_string(nq)
    CALL Init_Quadrature(xw,nq=nq,name=name_grid,err=err_grid)
    res_test = (err_grid ==0)
    CALL Logical_Test(test_var,test1=res_test,info=(info_grid // ': Overlap check: T = ' // TO_string(res_test)))
    IF (.NOT. res_test .OR. debug) THEN
      CALL Write_Quadrature(xw,nio=test_var%test_log_file_unit)
    END IF

    CALL Finalize_Test(test_var)

    !========================================================================================
    CALL dealloc_Quadrature(xw)

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'END ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------

  END SUBROUTINE Test_QuadratureChebyshevT_Rk16_QDUtil
  SUBROUTINE Test_QuadratureChebyshevT_costh_Rk16_QDUtil()
    USE QDUtil_Test_m
    USE QDUtil_String_m
    IMPLICIT NONE

    TYPE (test_t)                    :: test_var
    logical                          :: res_test

    TYPE (Quadrature_Rk16_t) :: xw
    integer :: nq,isym_grid,err_grid
    logical :: skip
    character (len=:), allocatable :: info_grid
    character (len=:), allocatable :: name_grid

    !----- for debuging --------------------------------------------------
    character (len=*), parameter :: name_sub='Test_QuadratureChebyshevT_costh_Rk16_QDUtil'
    logical, parameter :: debug = .FALSE.
    !logical, parameter :: debug = .TRUE.
    !-----------------------------------------------------------

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'BEGINNING ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------
    CALL Initialize_Test(test_var,test_name='QuadratureChebyshevT_costh_Rk16')

    !========================================================================================
    ! HO quadrature test
    name_grid = 'ChebyshevT_costh'
    nq = 127
    info_grid = name_grid // ' quadrature_nq=' // TO_string(nq)
    CALL Init_Quadrature(xw,nq=nq,name=name_grid,err=err_grid)
    res_test = (err_grid ==0)
    CALL Logical_Test(test_var,test1=res_test,info=(info_grid // ': Overlap check: T = ' // TO_string(res_test)))
    IF (.NOT. res_test .OR. debug) THEN
      CALL Write_Quadrature(xw,nio=test_var%test_log_file_unit)
    END IF

    CALL Finalize_Test(test_var)

    !========================================================================================
    CALL dealloc_Quadrature(xw)

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'END ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------

  END SUBROUTINE Test_QuadratureChebyshevT_costh_Rk16_QDUtil

  SUBROUTINE Test_QuadratureChebyshevU_Rk16_QDUtil()
    USE QDUtil_Test_m
    USE QDUtil_String_m
    IMPLICIT NONE

    TYPE (test_t)                    :: test_var
    logical                          :: res_test

    TYPE (Quadrature_Rk16_t) :: xw
    integer :: nq,isym_grid,err_grid
    logical :: skip
    character (len=:), allocatable :: info_grid
    character (len=:), allocatable :: name_grid

    !----- for debuging --------------------------------------------------
    character (len=*), parameter :: name_sub='Test_QuadratureChebyshevU_Rk16_QDUtil'
    logical, parameter :: debug = .FALSE.
    !logical, parameter :: debug = .TRUE.
    !-----------------------------------------------------------

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'BEGINNING ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------
    CALL Initialize_Test(test_var,test_name='QuadratureChebyshevU_Rk16')

    !========================================================================================
    ! HO quadrature test
    name_grid = 'ChebyshevU'
    nq = 127
    info_grid = name_grid // ' quadrature_nq=' // TO_string(nq)
    CALL Init_Quadrature(xw,nq=nq,name=name_grid,err=err_grid)
    res_test = (err_grid ==0)
    CALL Logical_Test(test_var,test1=res_test,info=(info_grid // ': Overlap check: T = ' // TO_string(res_test)))
    IF (.NOT. res_test .OR. debug) THEN
      CALL Write_Quadrature(xw,nio=test_var%test_log_file_unit)
    END IF

    CALL Finalize_Test(test_var)

    !========================================================================================
    CALL dealloc_Quadrature(xw)

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'END ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------

  END SUBROUTINE Test_QuadratureChebyshevU_Rk16_QDUtil
  SUBROUTINE Test_QuadratureChebyshevU_costh_Rk16_QDUtil()
    USE QDUtil_Test_m
    USE QDUtil_String_m
    IMPLICIT NONE

    TYPE (test_t)                    :: test_var
    logical                          :: res_test

    TYPE (Quadrature_Rk16_t) :: xw
    integer :: nq,isym_grid,err_grid
    logical :: skip
    character (len=:), allocatable :: info_grid
    character (len=:), allocatable :: name_grid

    !----- for debuging --------------------------------------------------
    character (len=*), parameter :: name_sub='Test_QuadratureChebyshevU_costh_Rk16_QDUtil'
    logical, parameter :: debug = .FALSE.
    !logical, parameter :: debug = .TRUE.
    !-----------------------------------------------------------

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'BEGINNING ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------
    CALL Initialize_Test(test_var,test_name='QuadratureChebyshevU_costh_Rk16')

    !========================================================================================
    ! HO quadrature test
    name_grid = 'ChebyshevU_costh'
    nq = 127
    info_grid = name_grid // ' quadrature_nq=' // TO_string(nq)
    CALL Init_Quadrature(xw,nq=nq,name=name_grid,err=err_grid)
    res_test = (err_grid ==0)
    CALL Logical_Test(test_var,test1=res_test,info=(info_grid // ': Overlap check: T = ' // TO_string(res_test)))
    IF (.NOT. res_test .OR. debug) THEN
      CALL Write_Quadrature(xw,nio=test_var%test_log_file_unit)
    END IF

    CALL Finalize_Test(test_var)

    !========================================================================================
    CALL dealloc_Quadrature(xw)

    !-----------------------------------------------------------
    IF (debug) THEN
      write(out_unit,*) 'END ',name_sub
    END IF
    flush(out_unit)
    !-----------------------------------------------------------

  END SUBROUTINE Test_QuadratureChebyshevU_costh_Rk16_QDUtil

#endif
END MODULE QDUtil_Quadrature_Rk16_m