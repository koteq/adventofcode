package main

import (
	"testing"
)

func TestAppend(t *testing.T) {
	m := Microwave{}
	m.Append(3)
	if m.display != 3 {
		t.Errorf("want 3; got %d", m.display)
	}
	m.Append(3)
	if m.display != 33 {
		t.Errorf("want 33; got %d", m.display)
	}
}

func TestMultiply(t *testing.T) {
	m := Microwave{}
	m.Multiply(11)
	if m.display != 0 {
		t.Errorf("want 0; got %d", m.display)
	}
	m = Microwave{123}
	m.Multiply(11)
	if m.display != 1353 {
		t.Errorf("want 1353; got %d", m.display)
	}
}

func TestDivide(t *testing.T) {
	m := Microwave{118}
	m.Divide(7)
	if m.display != 16 {
		t.Errorf("want 16; got %d", m.display)
	}
	m.Divide(7)
	if m.display != 2 {
		t.Errorf("want 2; got %d", m.display)
	}
}

func TestReplace(t *testing.T) {
	m := Microwave{101}
	m.Replace(1, 8)
	if m.display != 808 {
		t.Errorf("want 808; got %d", m.display)
	}
	m = Microwave{}
	m.Replace(0, 8)
	if m.display != 8 {
		t.Errorf("want 8; got %d", m.display)
	}
}

func TestOct(t *testing.T) {
	m := Microwave{123}
	m.Oct()
	if m.display != 173 {
		t.Errorf("want 173; got %d", m.display)
	}
	m.Oct()
	if m.display != 255 {
		t.Errorf("want 255; got %d", m.display)
	}
}

func TestBksp(t *testing.T) {
	m := Microwave{26}
	m.Bksp()
	if m.display != 2 {
		t.Errorf("want 2; got %d", m.display)
	}
	m.Bksp()
	if m.display != 0 {
		t.Errorf("want 0; got %d", m.display)
	}
}

func TestSeq(t *testing.T) {
	tests := []struct {
		input []byte
		want  int
	}{
		{[]byte("[9][oct][bksp]"), 1},
		{[]byte("[9][/2][/2]"), 2},
		{[]byte("[9][/2]"), 4},
		{[]byte("[9][oct][/2]"), 5},
		{[]byte("[9][*9][bksp]"), 8},
		{[]byte("[9]"), 9},
		{[]byte("[9][oct]"), 11},
		{[]byte("[9][oct][oct]"), 13},
		{[]byte("[9][/2][*9]"), 36},
		{[]byte("[9][*9][/2]"), 40},
		{[]byte("[9][9][/2]"), 49},
		{[]byte("[9][*9]"), 81},
		{[]byte("[9][*9][1->9]"), 89},
		{[]byte("[9][9]"), 99},
		{[]byte("[9][oct][9]"), 119},
		{[]byte("[9][*9][oct]"), 121},
		{[]byte("[9][9][oct]"), 143},
		{[]byte("[9][*9][*9]"), 729},
		{[]byte("[9][*9][9]"), 819},
		{[]byte("[9][9][*9]"), 891},
		{[]byte("[9][9][9]"), 999},
	}
	for _, tt := range tests {
		m := Microwave{}
		m.Press(tt.input)
		if m.display != tt.want {
			t.Errorf("got %d; want %d; input %s", m.display, tt.want, tt.input)
		}
	}
}

func TestSafety(t *testing.T) {
	m := Microwave{4096}
	m.Multiply(2)
	if m.display != 8192 {
		t.Errorf("got %d; want %d", m.display, 8192)
	}
	m.Multiply(2)
	if m.display != 8192 {
		t.Errorf("got %d; want %d", m.display, 8192)
	}
}
