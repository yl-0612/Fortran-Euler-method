program enshu_9_2
    implicit none 
    real(8)::x0,x_end,y0,dy0dx0,ym,y,x,h,f,d2ydx2,ynew,y_real,err
    integer::n,i,j,m 
    m=100
    do i=2,4
        n=10**i
        x0=0.0d0
        x_end=10.0d0
        y0=1.0d0
        dy0dx0=-1.0d0/4.0d0
        y_real=(sin(5.0d0*x_end)**2+cos(x_end))*exp(-x_end/4.0d0)
        h=(x_end-x0)/dble(n)
        ym=y0-h*dy0dx0+h**2/2*f(x0,y0)
        y=y0
        write(*,'(a,i5)')'n=',n
        if (i==2) open(10,file='100.txt',status='replace')
        if (i==3) open(10,file='1000.txt',status='replace')
        if (i==4) open(10,file='10000.txt',status='replace')
        do j=1,n 
            x=x0+(j-1)*h 
            if ((j-int(j/(n/m))*(n/m)==1).or.(n<=m))then
                write(10,'(2f14.8)')x,y
            end if
            d2ydx2=f(x,y)
            ynew=2*y-ym+d2ydx2*h**2
            ym=y 
            y=ynew 
        end do
        write(10,'(2f14.8)')x_end,y 
        close(10)
        err=abs(y-y_real)
        write(*,'(a,f14.10,a,es14.6)')'y(10)=',y,'err',err
    end do
end program 

function f(x,y)
    implicit none 
    real(8)::x,y,f
    f=(exp(-x/4.0d0)/2.0d0)*(-2.0d0*cos(x)+100.0d0*cos(10.0d0*x)+sin(x)-5.0d0*sin(10.0d0*x))+(1.0d0/16.0d0)*y 
end function
    