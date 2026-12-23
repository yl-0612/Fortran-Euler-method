program enshu_9_1
    implicit none
    integer::i,j,n,m
    real(8)::y,x,x0,x_end,h,dydx,y_real,err
    m=30
    do i=1,3
        n=3*10**i 
        y=2.0d0
        x0=-1.0d0
        x_end=2.0d0
        y_real=x_end-2.0d0+(y-x0+2.0d0)*exp(dble(x0-2.0d0)/2.0d0)
        h=(x_end-x0)/dble(n)
        write(*,*)'n=',n
        if (i==1) open(10,file='n30.txt',status='replace')
        if (i==2) open(10,file='n300.txt',status='replace')
        if (i==3) open(10,file='n3000.txt',status='replace') 
        do j=1,n
            x=x0+(j-1)*h
            if ((j-int(j/m)*(n/m)==1).or.(n<=m))then
                write(*,*)x,y
            end if 
            dydx=(1.0d0/2.0d0)*(x-y)
            y=y+dydx*h
        end do
        write(10,*)x_end,y 
        close(10)
        err=abs(y-y_real)
        write(*,*)'y(2)',y,'err=',err
    end do
end program 



