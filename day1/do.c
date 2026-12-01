#include <assert.h>
#include <stdio.h>
#include "input.h"

unsigned int example[] = {
    57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78, 57, 45, 57, 76, 43, 43, 76};

#define LENGTH 1000U
unsigned int counts[LENGTH];

void count(unsigned int *p, size_t len)
{
	for (size_t i = 0; i < len; i++) {
		assert(p[i] < LENGTH);
		counts[p[i]] = counts[p[i]] + 1;
	}
}

void debug_print_counts(void)
{
	for (size_t i = 0; i < LENGTH; i++) {
		if (counts[i] != 0)
			printf("%u: %u\n", i, counts[i]);
	}
}

unsigned int find_greatest(void)
{
	unsigned int max = 0;
	unsigned int max_i = 0;
	for (size_t i = 0; i < LENGTH; i++) {
		if (counts[i] > max) {
			max = counts[i];
			max_i = i;
		}
	}
	counts[max_i] = 0;
	return max_i;
}

unsigned int find_smallest(void)
{
	unsigned int min = 0xffffffff;
	unsigned int min_i = 0;
	for (size_t i = 0; i < LENGTH; i++) {
		if ((counts[i] > 0) && (counts[i] < min)) {
			min = counts[i];
			min_i = i;
		}
	}
	counts[min_i] = 0xffffffff;
	return min_i;
}

unsigned int solve_part1(unsigned int *p, size_t len)
{
	count(p, len);
	//debug_print_counts();
	return find_greatest() * find_greatest() * find_greatest();
}

unsigned int solve_part2(unsigned int *p, size_t len)
{
	count(p, len);
	return find_smallest() * find_smallest() * find_smallest();
}

#define ARRAY_LENGTH(x) (sizeof(x) / sizeof(x[0]))
#define INPUT input

int main(void)
{
	//printf("%d\n", solve_part1(INPUT, ARRAY_LENGTH(INPUT)));
	printf("%d\n", solve_part2(INPUT, ARRAY_LENGTH(INPUT)));
}
