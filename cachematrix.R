## makeCacheMatrix: creates a special "matrix" object (a list of functions)
## that can cache its inverse.
makeCacheMatrix <- function(x = matrix()) {
        inv <- NULL

        set <- function(y) {
                x <<- y
                inv <<- NULL
        }
        get <- function() x

        setinverse <- function(inverse) inv <<- inverse
        getinverse <- function() inv

        list(set = set,
             get = get,
             setinverse = setinverse,
             getinverse = getinverse)
}


## cacheSolve: returns the inverse of the special "matrix" from makeCacheMatrix.
## If the inverse is already cached, it returns that instead of recomputing.
cacheSolve <- function(x, ...) {
        inv <- x$getinverse()
        if (!is.null(inv)) {
                message("getting cached data")
                return(inv)
        }
        data <- x$get()
        inv <- solve(data, ...)
        x$setinverse(inv)
        inv
}
