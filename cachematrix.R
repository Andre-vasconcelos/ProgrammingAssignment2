## These functions cache the inverse of a matrix to avoid
## unnecessary repeated calculations.

## Creates a matrix object that stores and retrieves its inverse.
makeCacheMatrix <- function(x = matrix()) {
    
    inverse <- NULL
    
    set <- function(y) {
        x <<- y
        inverse <<- NULL
    }
    
    get <- function() x
    
    setinverse <- function(new_inverse) inverse <<- new_inverse
    
    getinverse <- function() inverse
    
    list(
        set = set,
        get = get,
        setinverse = setinverse,
        getinverse = getinverse
    )
}


## Computes the matrix inverse or retrieves it from the cache.
cacheSolve <- function(x, ...) {
    
    inverse <- x$getinverse()
    
    if(!is.null(inverse)) {
        message("getting cached data")
        return(inverse)
    }
    
    data <- x$get()
    
    inverse <- solve(data, ...)
    
    x$setinverse(inverse)
    
    inverse
}
