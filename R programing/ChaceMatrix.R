## R Functions for Caching the Inverse of a Matrix

## makeCacheMatrix:
## This function creates a special "matrix" object that can cache its inverse.
## It is a list containing four functions:
## 1. set(y): sets the value of the matrix.
## 2. get(): gets the value of the matrix.
## 3. setInverse(inverse): sets the value of the inverse.
## 4. getInverse(): gets the value of the inverse.
makeCacheMatrix <- function(mat = matrix()) {
    # Initialize the inverse property to NULL
    inv <- NULL

    # Function to set the matrix value
    set <- function(newMat) {
        # Assign the new matrix to 'mat' in the parent environment
        mat <<- newMat
        # Reset the cached inverse to NULL
        inv <<- NULL
    }

    # Function to get the matrix value
    get <- function() mat

    # Function to set the inverse value
    setInverse <- function(inverseMat) inv <<- inverseMat

    # Function to get the inverse value
    getInverse <- function() inv

    # Return the list of functions
    list(set = set,
         get = get,
         setInverse = setInverse,
         getInverse = getInverse)
}


## cacheSolve:
## This function computes the inverse of the special "matrix" created by
## makeCacheMatrix. If the inverse has already been calculated (and the
## matrix has not changed), then cacheSolve retrieves the inverse from the cache.
cacheSolve <- function(x, ...) {
    # Attempt to retrieve the cached inverse
    inv <- x$getInverse()

    # Check if the inverse is already cached (i.e., not NULL)
    if (!is.null(inv)) {
        message("getting cached data")
        # If it is cached, return it and stop execution
        return(inv)
    }

    # If the inverse is not cached, get the matrix data
    data <- x$get()

    # Calculate the inverse using the solve function
    inv <- solve(data, ...)

    # Cache the calculated inverse using the setInverse method
    x$setInverse(inv)

    # Return the inverse matrix
    inv
}
