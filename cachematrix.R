# Creates a special "matrix" list object that stores matrix x and caches its inverse inv[span_3](start_span)[span_3](end_span)[span_4](start_span)[span_4](end_span)[span_5](start_span)[span_5](end_span)
makeCacheMatrix <- function(x = matrix()) 
{
  inv <- NULL  # Initializes cached inverse as NULL[span_6](start_span)[span_6](end_span)[span_7](start_span)[span_7](end_span)[span_8](start_span)[span_8](end_span)

  # Updates matrix x in the parent environment and resets cached inv to NULL[span_9](start_span)[span_9](end_span)[span_10](start_span)[span_10](end_span)[span_11](start_span)[span_11](end_span)
  set <- function(y) {
    x <<- y
    inv <<- NULL
  }

  # Returns the stored matrix x[span_12](start_span)[span_12](end_span)[span_13](start_span)[span_13](end_span)[span_14](start_span)[span_14](end_span)
  get <- function() x

  # Saves the computed inverse in inv using lexical scoping (<<-)[span_15](start_span)[span_15](end_span)[span_16](start_span)[span_16](end_span)[span_17](start_span)[span_17](end_span)
  setinverse <- function(inverse) inv <<- inverse

  # Retrieves the cached inverse (or NULL if not yet computed)[span_18](start_span)[span_18](end_span)[span_19](start_span)[span_19](end_span)[span_20](start_span)[span_20](end_span)
  getinverse <- function() inv

  # Returns helper functions as a list[span_21](start_span)[span_21](end_span)[span_22](start_span)[span_22](end_span)[span_23](start_span)[span_23](end_span)
  list(set = set, get = get,
       setinverse = setinverse,
       getinverse = getinverse)
}

# Computes or retrieves the cached inverse of the special matrix created above[span_24](start_span)[span_24](end_span)[span_25](start_span)[span_25](end_span)
cacheSolve <- function(x, ...) {
  inv <- x$getinverse()  # Checks for an existing cached inverse[span_26](start_span)[span_26](end_span)[span_27](start_span)[span_27](end_span)

  # If cached, prints a message and returns the cached inverse without recomputing[span_28](start_span)[span_28](end_span)[span_29](start_span)[span_29](end_span)
  if (!is.null(inv)) {
    message("getting cached data")
    return(inv)
  }

  # Otherwise gets the matrix, computes its inverse with solve(), caches it, and returns it[span_30](start_span)[span_30](end_span)[span_31](start_span)[span_31](end_span)
  data <- x$get()
  inv <- solve(data, ...)
  x$setinverse(inv)
  inv
}
