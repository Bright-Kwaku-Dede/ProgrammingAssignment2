## These functions create a special "matrix" object that can cache its inverse
## and then compute the inverse, returning a cached value if it already exists.

## -----------------------------------------------------------------------------

## makeCacheMatrix: Creates a special "matrix" object (a list of functions) that
## can store a matrix and cache its inverse.

makeCacheMatrix <- function(x = matrix()) {
        # 'm' will hold the cached inverse of 'x'. Initialized to NULL.
        m <- NULL

        # Function to set a new matrix, clearing the cached inverse.
        set <- function(y) {
                x <<- y     # Assigns input matrix 'y' to 'x' in the parent environment
                m <<- NULL  # Clears the cached inverse 'm'
        }

        # Function to get the stored matrix.
        get <- function() x

        # Function to set (cache) the inverse.
        setInverse <- function(inverse) {
                m <<- inverse # Stores the calculated inverse into 'm'
        }

        # Function to get the cached inverse.
        getInverse <- function() m

        # Return a list of the four functions. This is the special "matrix" object.
        list(set = set, get = get,
             setInverse = setInverse,
             getInverse = getInverse)
}


## -----------------------------------------------------------------------------

## cacheSolve: Computes the inverse of the matrix returned by makeCacheMatrix.
## If the inverse is already cached and the matrix hasn't changed, it retrieves
## the inverse from the cache.

cacheSolve <- function(x, ...) {
        ## Retrieve the cached inverse value 'm'.
        m <- x$getInverse()

        ## Check if 'm' is NOT NULL (i.e., the inverse is already cached).
        if(!is.null(m)) {
                message("getting cached data")
                return(m) # Return the cached inverse
        }

        ## If not cached, get the original matrix data.
        data <- x$get()

        ## Calculate the inverse using the 'solve' function.
        m <- solve(data, ...)

        ## Cache the calculated inverse using the setInverse function.
        x$setInverse(m)

        ## Return a matrix that is the inverse of 'x'
        return(m)
}  