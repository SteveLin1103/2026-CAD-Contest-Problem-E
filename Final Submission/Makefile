CXX := g++
TARGET := solver
SOURCE := main_final.cpp

CXXFLAGS := -std=c++17 -O2 -DNDEBUG -Wall -Wextra -pedantic

.PHONY: all clean

all: $(TARGET)

$(TARGET): $(SOURCE)
	$(CXX) $(CXXFLAGS) $(SOURCE) -o $(TARGET)

clean:
	rm -f $(TARGET)
