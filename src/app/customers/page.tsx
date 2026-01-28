'use client';

import React, { useEffect, useState } from 'react';
import { useRouter } from 'next/navigation';
import { customerService } from '@/services/customerService';
import { Customer } from '@/types/customer';
import { Table, TableHeader, TableBody, TableRow, TableHead, TableCell, Button } from '@/components/ui';

export default function CustomersPage() {
  const router = useRouter();
  const [customers, setCustomers] = useState<Customer[]>([]);
  const [loading, setLoading] = useState(true);
  const [error, setError] = useState<string | null>(null);
  const [currentPage, setCurrentPage] = useState(0);
  const [totalPages, setTotalPages] = useState(0);
  const [totalElements, setTotalElements] = useState(0);
  const pageSize = 20;

  useEffect(() => {
    fetchCustomers(currentPage);
  }, [currentPage]);

  const fetchCustomers = async (page: number) => {
    try {
      setLoading(true);
      const data = await customerService.getCustomers(page, pageSize, 'customerName,asc');
      setCustomers(data.content);
      setTotalPages(data.totalPages);
      setTotalElements(data.totalElements);
      setError(null);
    } catch (err) {
      setError('Failed to load customers');
      console.error(err);
    } finally {
      setLoading(false);
    }
  };

  const handleDelete = async (customerNumber: string) => {
    if (!confirm('Are you sure you want to delete this customer?')) return;
    
    try {
      await customerService.deleteCustomer(customerNumber);
      fetchCustomers(currentPage);
    } catch (err) {
      alert(err instanceof Error ? err.message : 'Failed to delete customer');
      console.error(err);
    }
  };

  const handlePreviousPage = () => {
    if (currentPage > 0) {
      setCurrentPage(currentPage - 1);
    }
  };

  const handleNextPage = () => {
    if (currentPage < totalPages - 1) {
      setCurrentPage(currentPage + 1);
    }
  };

  if (loading) return <div className="p-6">Loading customers...</div>;
  if (error) return <div className="p-6 text-red-600">Error: {error}</div>;

  return (
    <div className="p-6">
      <div className="flex justify-between items-center mb-6">
        <div>
          <h1 className="text-2xl font-bold">Customer Management</h1>
          <p className="text-gray-600 mt-1">
            Showing {customers.length} of {totalElements} customers
          </p>
        </div>
        <Button onClick={() => router.push('/customers/new')}>
          Add New Customer
        </Button>
      </div>
      
      <div className="bg-white shadow rounded-lg overflow-hidden">
        <Table>
          <TableHeader>
            <TableRow>
              <TableHead>Customer Number</TableHead>
              <TableHead>Name</TableHead>
              <TableHead>Phone</TableHead>
              <TableHead>Credit Limit</TableHead>
              <TableHead>Credit Score</TableHead>
              <TableHead>Actions</TableHead>
            </TableRow>
          </TableHeader>
          <TableBody>
            {customers.length === 0 ? (
              <TableRow>
                <TableCell colSpan={6} className="text-center text-gray-500 py-8">
                  No customers found. Click "Add New Customer" to create one.
                </TableCell>
              </TableRow>
            ) : (
              customers.map((customer) => (
                <TableRow key={customer.customerNumber}>
                  <TableCell>
                    <div 
                      className="cursor-pointer font-mono text-blue-600 hover:text-blue-800" 
                      onClick={() => router.push(`/customers/${customer.customerNumber}`)}
                    >
                      {customer.customerNumber}
                    </div>
                  </TableCell>
                  <TableCell>
                    <div 
                      className="cursor-pointer" 
                      onClick={() => router.push(`/customers/${customer.customerNumber}`)}
                    >
                      {customer.customerName}
                    </div>
                  </TableCell>
                  <TableCell>
                    <div 
                      className="cursor-pointer" 
                      onClick={() => router.push(`/customers/${customer.customerNumber}`)}
                    >
                      {customer.customerPhone}
                    </div>
                  </TableCell>
                  <TableCell>
                    <div 
                      className="cursor-pointer" 
                      onClick={() => router.push(`/customers/${customer.customerNumber}`)}
                    >
                      ${customer.customerCreditLimit.toLocaleString('en-US', { minimumFractionDigits: 2, maximumFractionDigits: 2 })}
                    </div>
                  </TableCell>
                  <TableCell>
                    <div 
                      className="cursor-pointer" 
                      onClick={() => router.push(`/customers/${customer.customerNumber}`)}
                    >
                      {customer.creditScore ? (
                        <span className={`px-2 py-1 rounded text-xs font-semibold ${
                          customer.creditScore >= 740 ? 'bg-green-100 text-green-800' :
                          customer.creditScore >= 670 ? 'bg-blue-100 text-blue-800' :
                          customer.creditScore >= 580 ? 'bg-yellow-100 text-yellow-800' :
                          'bg-red-100 text-red-800'
                        }`}>
                          {customer.creditScore}
                        </span>
                      ) : (
                        <span className="text-gray-400">N/A</span>
                      )}
                    </div>
                  </TableCell>
                  <TableCell>
                    <div className="flex gap-2">
                      <Button 
                        size="sm" 
                        onClick={(e) => {
                          e.stopPropagation();
                          router.push(`/customers/${customer.customerNumber}/edit`);
                        }}
                      >
                        Edit
                      </Button>
                      <Button 
                        size="sm" 
                        variant="danger" 
                        onClick={(e) => {
                          e.stopPropagation();
                          handleDelete(customer.customerNumber);
                        }}
                      >
                        Delete
                      </Button>
                    </div>
                  </TableCell>
                </TableRow>
              ))
            )}
          </TableBody>
        </Table>
      </div>

      {totalPages > 1 && (
        <div className="flex justify-between items-center mt-4">
          <Button
            variant="secondary"
            onClick={handlePreviousPage}
            disabled={currentPage === 0}
          >
            Previous
          </Button>
          <span className="text-gray-600">
            Page {currentPage + 1} of {totalPages}
          </span>
          <Button
            variant="secondary"
            onClick={handleNextPage}
            disabled={currentPage >= totalPages - 1}
          >
            Next
          </Button>
        </div>
      )}
    </div>
  );
}
