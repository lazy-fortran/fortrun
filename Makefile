# Makefile for fortrun project

# Allow additional arguments to be passed
ARGS ?=

# FPM flags
FPM_FLAGS = --flag '-cpp'

.PHONY: all build test clean help coverage install debug example

# Default target
all: build

# Build the project
build:
	fpm build $(FPM_FLAGS) $(ARGS)

# Run all tests
test:
	fpm test $(FPM_FLAGS) $(ARGS)

# Generate coverage report
coverage:
	@echo "Building with coverage flags..."
	@fpm build --flag '-cpp -fprofile-arcs -ftest-coverage'
	@echo "Running tests with coverage..."
	@fpm test --flag '-cpp -fprofile-arcs -ftest-coverage' || true
	@echo "Generating coverage report..."
	@mkdir -p coverage
	@gcovr --root . \
		--exclude 'build/*' \
		--exclude 'test/*' \
		--exclude 'example/*' \
		--exclude 'packages/*' \
		--html-details -o coverage/index.html \
		--print-summary
	@echo "Coverage report generated: coverage/index.html"

# Install the project
install:
	chmod +x install.sh && ./install.sh $(ARGS)

# Run examples
example:
	fpm run fortrun -- example/basic/hello/hello.f90

# Clean build artifacts
clean:
	fpm clean --skip
	rm -rf coverage/
	find . -name '*.gcda' -delete 2>/dev/null || true
	find . -name '*.gcno' -delete 2>/dev/null || true

# Debug build
debug:
	fpm run fortrun -- $(ARGS) --debug

# Help target
help:
	@echo "Available targets:"
	@echo "  build     - Compile the project"
	@echo "  test      - Run all tests"
	@echo "  coverage  - Generate HTML coverage report"
	@echo "  install   - Install the fortrun CLI"
	@echo "  example   - Run basic examples"
	@echo "  debug     - Run with debug output"
	@echo "  clean     - Clean build artifacts"
	@echo "  help      - Show this help message"
